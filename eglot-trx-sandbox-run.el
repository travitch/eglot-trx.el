;;; eglot-trx-sandbox-run.el --- Run programs in a sandbox and collect output  -*- lexical-binding: t; -*-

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

;; `eglot-trx-sandbox-run' runs a program that processes untrusted data
;; once, asynchronously, confined by a sandbox profile, and gives its
;; output.  The program is not trusted either: its output is bounded in
;; size, and it is killed if it takes too long.

;;; Code:

(require 'cl-lib)
(require 'eglot-trx-sandbox-profile)

(cl-defstruct (eglot-trx-sandbox-run--run
               (:constructor eglot-trx-sandbox-run--make)
               (:copier nil))
  "A running program."
  process pipe timer done max-size
  (size 0) (chunks nil) (errors ""))

(defconst eglot-trx-sandbox-run--max-errors 16384
  "The size of the error output kept: its end.")

(defvar eglot-trx-sandbox-run--runs nil
  "The programs running.")

(defun eglot-trx-sandbox-run--stop (run)
  "Kill the program of RUN, and forget it.
Return nil if that was done already."
  (when (memq run eglot-trx-sandbox-run--runs)
    (setq eglot-trx-sandbox-run--runs (delq run eglot-trx-sandbox-run--runs))
    (when (eglot-trx-sandbox-run--run-timer run)
      (cancel-timer (eglot-trx-sandbox-run--run-timer run)))
    (dolist (process (list (eglot-trx-sandbox-run--run-process run)
                           (eglot-trx-sandbox-run--run-pipe run)))
      (when process
        (set-process-filter process #'ignore)
        (set-process-sentinel process #'ignore)
        (delete-process process)))
    t))

(defun eglot-trx-sandbox-run-stop-all ()
  "Kill the programs running, without calling anything back."
  (mapc #'eglot-trx-sandbox-run--stop
        (copy-sequence eglot-trx-sandbox-run--runs)))

(defun eglot-trx-sandbox-run--finish (run status)
  "End RUN, and tell its caller STATUS and what it wrote."
  (when (eglot-trx-sandbox-run--stop run)
    (funcall (eglot-trx-sandbox-run--run-done run) status
             (apply #'concat (nreverse (eglot-trx-sandbox-run--run-chunks run)))
             (decode-coding-string (eglot-trx-sandbox-run--run-errors run)
                                   'utf-8))))

(defun eglot-trx-sandbox-run--sentinel (run)
  "End RUN if the process and the pipe of its errors have ended.
One may be seen to end before all of the other's output was read."
  (let ((process (eglot-trx-sandbox-run--run-process run)))
    (when (and process
               (not (process-live-p process))
               (not (process-live-p (eglot-trx-sandbox-run--run-pipe run))))
      (eglot-trx-sandbox-run--finish
       run (if (eq 'exit (process-status process))
               (process-exit-status process)
             'killed)))))

(cl-defun eglot-trx-sandbox-run (name command done
                                      &key input read socket
                                      (max-size (* 32 1024 1024))
                                      (timeout 30))
  "Run COMMAND, a list of strings, by the sandbox profile NAME.
When it ends, call DONE with STATUS, OUTPUT and ERRORS.  STATUS is its
exit status; or `killed', by a signal; or, if it was stopped, `size' as
it wrote more than MAX-SIZE bytes, or `time' as it took more than TIMEOUT
seconds.  OUTPUT is a unibyte string, and ERRORS the end of what it wrote
to standard error.

INPUT is a string to write to its standard input.  READ and SOCKET are as
for `eglot-trx-sandbox-wrap'.

Return a function that stops the program; DONE is not called then, nor
before this returns.  Signal an error if there is no sandbox, or COMMAND
cannot be started."
  (add-hook 'kill-emacs-hook #'eglot-trx-sandbox-run-stop-all)
  (let* ((default-directory (if (eq 'none (eglot-trx-sandbox--backend))
                                temporary-file-directory
                              "/"))
         (run (eglot-trx-sandbox-run--make :done done :max-size max-size))
         (sentinel (lambda (&rest _) (eglot-trx-sandbox-run--sentinel run))))
    (pcase-let ((`(,command . ,process-environment)
                 (eglot-trx-sandbox-wrap name command :read read :socket socket)))
      (push run eglot-trx-sandbox-run--runs)
      (condition-case err
          (progn
            (setf (eglot-trx-sandbox-run--run-pipe run)
                  (make-pipe-process
                   :name (format "eglot-trx-%s errors" name)
                   :noquery t
                   :coding 'binary
                   :filter
                   (lambda (_ string)
                     (let ((all (concat (eglot-trx-sandbox-run--run-errors run)
                                        string)))
                       (setf (eglot-trx-sandbox-run--run-errors run)
                             (substring all (- (min (length all)
                                                    eglot-trx-sandbox-run--max-errors))))))
                   :sentinel sentinel))
            (setf (eglot-trx-sandbox-run--run-process run)
                  (make-process
                   :name (format "eglot-trx-%s" name)
                   :command command
                   :coding 'binary
                   :connection-type 'pipe
                   :noquery t
                   :stderr (eglot-trx-sandbox-run--run-pipe run)
                   :filter
                   (lambda (_ string)
                     (push string (eglot-trx-sandbox-run--run-chunks run))
                     (when (> (cl-incf (eglot-trx-sandbox-run--run-size run)
                                       (length string))
                              max-size)
                       (setf (eglot-trx-sandbox-run--run-chunks run) nil)
                       (eglot-trx-sandbox-run--finish run 'size)))
                   :sentinel sentinel))
            (setf (eglot-trx-sandbox-run--run-timer run)
                  (run-with-timer timeout nil #'eglot-trx-sandbox-run--finish
                                  run 'time))
            (when input
              ;; If it has ended already, the sentinel says why.
              (ignore-errors
                (process-send-string (eglot-trx-sandbox-run--run-process run)
                                     input)
                (process-send-eof (eglot-trx-sandbox-run--run-process run)))))
        (error (eglot-trx-sandbox-run--stop run)
               (signal (car err) (cdr err)))))
    (lambda () (eglot-trx-sandbox-run--stop run))))

(defun eglot-trx-sandbox-run-describe (program status errors)
  "Return a message saying how PROGRAM failed.
STATUS and ERRORS are as `eglot-trx-sandbox-run' gives them."
  (pcase status
    ('size (format "%s was stopped: it wrote too much" program))
    ('time (format "%s was stopped: it took too long" program))
    (_ (format "%s failed: %s" program
               (or (car (last (split-string errors "[\r\n]+" t "[ \t]+")))
                   (if (eq status 'killed) "killed by a signal"
                     (format "exit status %s" status)))))))

(provide 'eglot-trx-sandbox-run)
;;; eglot-trx-sandbox-run.el ends here
