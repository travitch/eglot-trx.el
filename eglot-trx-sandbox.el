;;; eglot-trx-sandbox.el --- Parse untrusted data in a sandboxed process  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tristan Ravitch

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Parsers written in C, such as libxml2, are not something to run on
;; web pages in the Emacs one works in.  `eglot-trx-sandbox-parse-html'
;; runs them in a subprocess instead: a batch Emacs running
;; eglot-trx-sandbox-worker.el, without network access, which can read
;; Emacs's installation and system libraries, but not the home
;; directory, and write nothing.  `eglot-trx-sandbox-backend' says how
;; it is confined.  It gets its input in a temporary directory of its
;; own, and answers on its standard output.
;;
;; The subprocess is started when needed and reused, but not for long,
;; so that a page that takes it over cannot tamper with many others.
;; What it answers is not trusted either: answers are JSON, bounded in
;; size, and checked.  They are never read with `read', since strings
;; read could have text properties, such as `display' properties with
;; code that Emacs evaluates when showing them.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'eglot-trx)

(defgroup eglot-trx-sandbox nil
  "Parsing untrusted data in a sandboxed process."
  :group 'eglot-trx
  :prefix "eglot-trx-sandbox-")

(defcustom eglot-trx-sandbox-backend 'auto
  "How the process parsing untrusted data, such as web pages, is confined.
`bwrap' uses bubblewrap (Linux), `sandbox-exec' the program of that
name (macOS); if the program is missing, parsing fails.  `none' runs
the process unconfined.  `auto' is `bwrap' on GNU/Linux, `sandbox-exec'
on macOS, and on Windows `none', with a warning; on other systems
parsing fails, and `none' must be chosen explicitly."
  :type '(choice (const :tag "By operating system" auto)
                 (const :tag "bubblewrap" bwrap)
                 (const :tag "sandbox-exec" sandbox-exec)
                 (const :tag "No sandbox" none)))

(defcustom eglot-trx-sandbox-extra-paths nil
  "More files and directories that the sandboxed process may read.
System libraries and Emacs's installation are found automatically; add
to these if Emacs needs libraries in unusual places to start."
  :type '(repeat file))

(defcustom eglot-trx-sandbox-timeout 10
  "Seconds after which the process is killed if it has not answered."
  :type 'number)

(defcustom eglot-trx-sandbox-idle-timeout 60
  "Seconds after which the process is stopped if it is not used."
  :type 'number)

(defconst eglot-trx-sandbox--max-requests 20
  "The number of requests after which the process is replaced.")

(defconst eglot-trx-sandbox--max-answer (* 64 1024 1024)
  "The size in bytes of the largest answer accepted.")

(defconst eglot-trx-sandbox--max-memory (* 2 1024 1024 1024)
  "The address space of the process in bytes, if prlimit is available.")

;;;; Backends

(defvar eglot-trx-sandbox--warned nil
  "Non-nil once the user was warned that there is no sandbox.")

(defun eglot-trx-sandbox--backend ()
  "Return the backend to use: `bwrap', `sandbox-exec' or `none'.
Signal an error if `eglot-trx-sandbox-backend' is `auto' and there is
none for this system."
  (if (not (eq eglot-trx-sandbox-backend 'auto))
      eglot-trx-sandbox-backend
    (pcase system-type
      ('gnu/linux 'bwrap)
      ('darwin 'sandbox-exec)
      ((or 'windows-nt 'cygwin 'ms-dos)
       (unless eglot-trx-sandbox--warned
         (setq eglot-trx-sandbox--warned t)
         (display-warning
          'eglot-trx
          (concat "There is no sandbox for Windows: documentation pages are"
                  " parsed in an unconfined process.  Set"
                  " `eglot-trx-sandbox-backend' to `none' to accept this and"
                  " silence the warning.")))
       'none)
      (_ (error "No sandbox for %s; to parse without one, set %s to `none'"
                system-type 'eglot-trx-sandbox-backend)))))

(defun eglot-trx-sandbox--program (name guidance)
  "Return the absolute name of the program NAME.
If it is not installed, signal an error with GUIDANCE."
  (or (executable-find name)
      (error "Program `%s' not found: %s, or set %s to `none' to do without a sandbox"
             name guidance 'eglot-trx-sandbox-backend)))

(defun eglot-trx-sandbox--worker-file ()
  "Return the file with the program of the process."
  (or (locate-library "eglot-trx-sandbox-worker")
      (error "Cannot find eglot-trx-sandbox-worker.el")))

(defun eglot-trx-sandbox--emacs ()
  "Return the file name of this Emacs, symbolic links resolved."
  (file-truename (expand-file-name invocation-name invocation-directory)))

(defun eglot-trx-sandbox--readable-paths (directory)
  "Return the paths, besides the system's, that the process must read.
These are the parts of Emacs's installation, which may be anywhere, the
program, DIRECTORY and `eglot-trx-sandbox-extra-paths'."
  (delete-dups
   (cl-loop for path in `(,(file-name-directory (eglot-trx-sandbox--emacs))
                          ,lisp-directory ,data-directory ,exec-directory
                          ;; The system's directory of native code.
                          ,@(last (bound-and-true-p native-comp-eln-load-path))
                          ,(eglot-trx-sandbox--worker-file)
                          ,directory
                          ,@eglot-trx-sandbox-extra-paths)
            when path
            collect (directory-file-name (expand-file-name path)))))

(defun eglot-trx-sandbox--emacs-command (worker)
  "Return the command running the program in the file WORKER."
  (list (eglot-trx-sandbox--emacs) "-Q" "--batch"
        ;; Compiling would need to run and write other things.
        "--eval" "(setq native-comp-jit-compilation nil)"
        "-l" worker "-f" "eglot-trx-sandbox-worker-main"))

(defun eglot-trx-sandbox--bwrap-command (directory)
  "Return the command running the process with bubblewrap.
DIRECTORY is that of its input."
  (let ((bwrap (eglot-trx-sandbox--program
                "bwrap" "install bubblewrap (the package `bubblewrap' of most distributions)"))
        (prlimit (executable-find "prlimit")))
    (append
     (when prlimit
       (list prlimit (format "--as=%d" eglot-trx-sandbox--max-memory)
             "--core=0" "--"))
     (list bwrap "--unshare-all" "--die-with-parent" "--new-session"
           "--cap-drop" "ALL")
     (cl-loop for path in (append '("/usr" "/lib" "/lib64" "/etc/ld.so.cache"
                                    "/nix/store" "/gnu/store")
                                  (eglot-trx-sandbox--readable-paths directory))
              append (list "--ro-bind-try" path path))
     (list "--dev" "/dev" "--remount-ro" "/dev" "--remount-ro" "/"
           "--chdir" "/" "--")
     (eglot-trx-sandbox--emacs-command (eglot-trx-sandbox--worker-file)))))

(defun eglot-trx-sandbox--seatbelt-profile (directory)
  "Return the profile for sandbox-exec, a string.
DIRECTORY is that of the process's input."
  (cl-flet ((rules (paths)
              ;; Rules apply to names without symbolic links.
              (mapconcat (lambda (path)
                           (let ((name (file-truename path)))
                             (format "(%s %S)"
                                     (if (file-directory-p name) "subpath" "literal")
                                     (substring-no-properties name))))
                         paths " ")))
    (concat
     "(version 1)\n(deny default)\n"
     ;; What any program needs to start.
     "(import \"system.sb\")\n"
     "(deny network*)\n"
     (format "(allow process-exec (literal %S))\n" (eglot-trx-sandbox--emacs))
     "(allow sysctl-read)\n"
     ;; Names and attributes, but not contents, to follow symbolic links.
     "(allow file-read-metadata)\n"
     (format "(allow file-read* (literal \"/\") %s)\n"
             (rules (append (cl-remove-if-not
                             #'file-exists-p
                             ;; Libraries of the system, Homebrew,
                             ;; MacPorts and Nix.
                             '("/usr/lib" "/usr/share" "/System/Library"
                               "/usr/local" "/opt/homebrew" "/opt/local"
                               "/nix/store"))
                            (eglot-trx-sandbox--readable-paths directory)))))))

(defun eglot-trx-sandbox--command (backend directory)
  "Return the command running the process with BACKEND.
DIRECTORY is that of its input."
  (pcase backend
    ('bwrap (eglot-trx-sandbox--bwrap-command directory))
    ('sandbox-exec
     (append (list (eglot-trx-sandbox--program
                    "sandbox-exec" "it should come with macOS, in /usr/bin")
                   "-p" (eglot-trx-sandbox--seatbelt-profile directory))
             (eglot-trx-sandbox--emacs-command
              (file-truename (eglot-trx-sandbox--worker-file)))))
    ('none (eglot-trx-sandbox--emacs-command (eglot-trx-sandbox--worker-file)))
    (_ (error "Unknown `eglot-trx-sandbox-backend': %S" backend))))

;;;; The process

(cl-defstruct (eglot-trx-sandbox--request
               (:constructor eglot-trx-sandbox--make-request)
               (:copier nil))
  "A call of a function of eglot-trx-sandbox-worker.el."
  function argument done)

(defvar eglot-trx-sandbox--process nil
  "The process, or nil.")

(defvar eglot-trx-sandbox--current nil
  "The request that the process is answering, or nil.")

(defvar eglot-trx-sandbox--queue nil
  "The requests not yet sent, oldest first.")

(defvar eglot-trx-sandbox--timer nil
  "Timer for the end of the current request, or of the idle process.")

(defun eglot-trx-sandbox--set-timer (seconds function)
  "Call FUNCTION in SECONDS, instead of what was planned.
SECONDS nil plans nothing."
  (when eglot-trx-sandbox--timer
    (cancel-timer eglot-trx-sandbox--timer))
  (setq eglot-trx-sandbox--timer
        (and seconds (run-with-timer seconds nil function))))

(defun eglot-trx-sandbox--start (backend)
  "Start and return the process, confined by BACKEND."
  (let* ((directory (file-truename (make-temp-file "eglot-trx-sandbox" t)))
         (default-directory (if (eq backend 'none) temporary-file-directory "/"))
         ;; Nothing secret in the environment; but Windows programs do
         ;; not run without some of it.
         (process-environment (if (eq backend 'none) process-environment
                                '("LANG=C.UTF-8" "PATH=/usr/bin:/bin")))
         (errors (generate-new-buffer " *eglot-trx-sandbox errors*" t))
         (process (condition-case err
                      (make-process :name "eglot-trx-sandbox"
                                    :command (eglot-trx-sandbox--command
                                              backend directory)
                                    :coding 'binary
                                    :connection-type 'pipe
                                    :noquery t
                                    :stderr errors
                                    :filter #'eglot-trx-sandbox--filter
                                    :sentinel #'eglot-trx-sandbox--sentinel)
                    (error (delete-directory directory t)
                           (kill-buffer errors)
                           (signal (car err) (cdr err))))))
    (when-let* ((pipe (get-buffer-process errors)))
      (set-process-query-on-exit-flag pipe nil)
      (set-process-filter pipe #'eglot-trx-sandbox--errors-filter)
      (set-process-sentinel pipe #'ignore))
    (add-hook 'kill-emacs-hook #'eglot-trx-sandbox--stop)
    (process-put process :directory directory)
    (process-put process :errors errors)
    (process-put process :backend backend)
    (process-put process :requests 0)
    (setq eglot-trx-sandbox--process process)))

(defun eglot-trx-sandbox--errors-filter (pipe string)
  "Keep the end of the error output STRING of the process, from PIPE."
  (when (buffer-live-p (process-buffer pipe))
    (with-current-buffer (process-buffer pipe)
      (goto-char (point-max))
      (insert string)
      (delete-region (point-min) (max (point-min) (- (point-max) 1000))))))

(defun eglot-trx-sandbox--stop ()
  "Stop the process, if any, leaving the current request alone."
  (when-let* ((process eglot-trx-sandbox--process))
    (setq eglot-trx-sandbox--process nil)
    (set-process-sentinel process #'ignore)
    (delete-process process)
    (ignore-errors (delete-directory (process-get process :directory) t))
    (let ((errors (process-get process :errors)))
      (when (buffer-live-p errors)
        (when-let* ((pipe (get-buffer-process errors)))
          (delete-process pipe))
        (kill-buffer errors)))))

(defun eglot-trx-sandbox--live-process ()
  "Return the process, starting or replacing it if needed."
  (let ((backend (eglot-trx-sandbox--backend))
        (process eglot-trx-sandbox--process))
    (if (and process (process-live-p process)
             (eq backend (process-get process :backend))
             (< (process-get process :requests)
                eglot-trx-sandbox--max-requests))
        process
      (eglot-trx-sandbox--stop)
      (eglot-trx-sandbox--start backend))))

(defun eglot-trx-sandbox--failure (process what)
  "Return a message saying that WHAT happened to PROCESS, and why."
  (let ((errors (process-get process :errors)))
    (when-let* ((pipe (and (buffer-live-p errors) (get-buffer-process errors))))
      (cl-loop repeat 10 while (accept-process-output pipe 0.05)))
    (format "The sandboxed parser (%s) %s: %s"
            (process-get process :backend) what
            (or (and (buffer-live-p errors)
                     (with-current-buffer errors
                       (car (last (split-string (buffer-string) "\n" t)))))
                (format "%s %s" (process-status process)
                        (process-exit-status process))))))

(defun eglot-trx-sandbox--write-argument (process argument)
  "Write the string ARGUMENT to a file for PROCESS, and return its name."
  (let ((file (expand-file-name "argument" (process-get process :directory)))
        (coding-system-for-write 'utf-8-unix)
        (write-region-inhibit-fsync t))
    (write-region argument nil file nil 'silent)
    file))

(defun eglot-trx-sandbox--finish (request status value)
  "Answer REQUEST, if it is the current one, with STATUS and VALUE.
Then go on with the next one."
  (when (and request (eq request eglot-trx-sandbox--current))
    (setq eglot-trx-sandbox--current nil)
    (eglot-trx-sandbox--set-timer (and eglot-trx-sandbox--process
                                       eglot-trx-sandbox-idle-timeout)
                                  #'eglot-trx-sandbox--stop)
    (with-demoted-errors "eglot-trx-sandbox: %S"
      (funcall (eglot-trx-sandbox--request-done request) status value))
    (eglot-trx-sandbox--next)))

(defun eglot-trx-sandbox--fail (message)
  "Stop the process and fail the current request with MESSAGE."
  (eglot-trx-sandbox--stop)
  (eglot-trx-sandbox--finish eglot-trx-sandbox--current 'error message))

(defun eglot-trx-sandbox--next ()
  "Send the next request, unless the process is busy."
  (when-let* (((null eglot-trx-sandbox--current))
              (request (pop eglot-trx-sandbox--queue)))
    (setq eglot-trx-sandbox--current request)
    (condition-case err
        (let ((process (eglot-trx-sandbox--live-process)))
          (cl-incf (process-get process :requests))
          (process-put process :chunks nil)
          (process-put process :size 0)
          (eglot-trx-sandbox--set-timer
           eglot-trx-sandbox-timeout
           (lambda ()
             (eglot-trx-sandbox--fail
              (format "The sandboxed parser took more than %s seconds"
                      eglot-trx-sandbox-timeout))))
          (condition-case err
              (process-send-string
               process
               (concat (eglot-trx-sandbox--request-function request) " "
                       (encode-coding-string
                        (eglot-trx-sandbox--write-argument
                         process (eglot-trx-sandbox--request-argument request))
                        'utf-8)
                       "\n"))
            (error
             ;; If it ended, say why, unless the sentinel did.
             (if (process-live-p process)
                 (signal (car err) (cdr err))
               (when (eq request eglot-trx-sandbox--current)
                 (eglot-trx-sandbox--fail
                  (eglot-trx-sandbox--failure process "ended")))))))
      (error
       (when (eq request eglot-trx-sandbox--current)
         (eglot-trx-sandbox--fail (error-message-string err)))))))

(defun eglot-trx-sandbox--filter (process string)
  "Collect the output STRING of PROCESS, and handle complete answers."
  (when (eq process eglot-trx-sandbox--process)
    (cond
     ;; It has nothing to say unasked.
     ((null eglot-trx-sandbox--current) (eglot-trx-sandbox--stop))
     ((> (cl-incf (process-get process :size) (length string))
         eglot-trx-sandbox--max-answer)
      (eglot-trx-sandbox--fail "The sandboxed parser's answer is too large"))
     (t
      (push string (process-get process :chunks))
      (when (string-suffix-p "\n" string)
        (let ((answer (apply #'concat (nreverse (process-get process :chunks)))))
          (process-put process :chunks nil)
          (pcase (condition-case nil
                     (json-parse-string answer :object-type 'plist)
                   (error 'malformed))
            ('malformed
             (eglot-trx-sandbox--fail
              (eglot-trx-sandbox--failure process "gave a malformed answer")))
            (`(:error ,(and message (pred stringp)))
             (eglot-trx-sandbox--finish eglot-trx-sandbox--current
                                        'error message))
            (value
             (eglot-trx-sandbox--finish eglot-trx-sandbox--current
                                        'ok value)))))))))

(defun eglot-trx-sandbox--sentinel (process _event)
  "Fail the current request if PROCESS ended."
  (when (and (eq process eglot-trx-sandbox--process)
             (not (process-live-p process)))
    (eglot-trx-sandbox--fail (eglot-trx-sandbox--failure process "ended"))))

(defun eglot-trx-sandbox-call (function argument done)
  "Call FUNCTION with the string ARGUMENT in the sandboxed process.
FUNCTION is a name in `eglot-trx-sandbox-worker--functions'.  Then call
DONE with STATUS and VALUE: `ok' and the function's value, made of JSON
types, which must be checked since the process is not to be trusted, or
`error' and a message.  If the process cannot be started, DONE is
called at once.

Return a function that withdraws the request if it was not sent to the
process yet; otherwise it does nothing, and DONE is still called."
  (let ((request (eglot-trx-sandbox--make-request
                  :function function :argument argument :done done)))
    (setq eglot-trx-sandbox--queue
          (nconc eglot-trx-sandbox--queue (list request)))
    (eglot-trx-sandbox--next)
    (lambda ()
      (setq eglot-trx-sandbox--queue
            (delq request eglot-trx-sandbox--queue)))))

;;;; HTML

(defun eglot-trx-sandbox--decode-dom (tokens)
  "Return the DOM represented by the vector TOKENS, or signal an error.
See `eglot-trx-sandbox-worker--parse-html' for the representation."
  (let ((i 0) (root nil)
        ;; The open elements, innermost first, each (MISSING . REVERSED):
        ;; the number of children to come, and the node so far, reversed.
        (open nil))
    (cl-flet ((next (pred)
                (let ((token (aref tokens i)))
                  (unless (funcall pred token)
                    (error "Malformed DOM"))
                  (cl-incf i)
                  token)))
      (unless (equal tokens [])
        (while (or (= i 0) open)
          (let* ((node (next (lambda (token)
                               (or (stringp token) (natnump token)))))
                 (complete t))
            (when (natnump node)
              (let ((tag (intern (next #'stringp)))
                    (attributes
                     (cl-loop repeat (next #'natnump)
                              collect (cons (intern (next #'stringp))
                                            (next #'stringp)))))
                (if (zerop node)
                    (setq node (list tag attributes))
                  (push (list node attributes tag) open)
                  (setq complete nil))))
            ;; Add the node to its parent; that may complete it, and so on.
            (while complete
              (if (null open)
                  (setq root node complete nil)
                (push node (cdar open))
                (if (zerop (cl-decf (caar open)))
                    (setq node (nreverse (cdr (pop open))))
                  (setq complete nil))))))
        (unless (= i (length tokens))
          (error "Malformed DOM")))
      root)))

(defun eglot-trx-sandbox-parse-html (html done)
  "Parse the string HTML in the sandboxed process, then call DONE.
DONE gets `ok' and the DOM, as `libxml-parse-html-region' returns it,
or `error' and a message.  Return a function as
`eglot-trx-sandbox-call' does."
  (eglot-trx-sandbox-call
   "parse-html" html
   (lambda (status value)
     (when (eq status 'ok)
       (condition-case nil
           (setq value (eglot-trx-sandbox--decode-dom value))
         (error (setq status 'error
                      value "Malformed answer of the sandboxed parser"))))
     (funcall done status value))))

(provide 'eglot-trx-sandbox)
;;; eglot-trx-sandbox.el ends here
