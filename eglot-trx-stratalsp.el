;;; eglot-trx-stratalsp.el --- eglot-trx extensions for the Strata Core language server  -*- lexical-binding: t; -*-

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

;; Extensions specific to stratalsp, the language server for Strata
;; Core files (.core.st).  This file is loaded automatically when a
;; `stratalsp/...' extension is enabled.
;;
;; Everything stratalsp offers over LSP is standard (hover,
;; definitions, type definitions, references, highlights, document
;; symbols, call hierarchy, diagnostics and semantic tokens with
;; standard types and modifiers), and Eglot uses it all on its own.
;; These extensions add what is specific to it:
;;
;; `stratalsp/heap-api' tells the server whether to elaborate Core's
;; opt-in heap API (see `eglot-trx-stratalsp-heap-api').  The server
;; must be restarted for this to take effect.
;;
;; `stratalsp/debug' shows the server's analysis of the current buffer
;; (`eglot-trx-stratalsp-dump') and the DDM elaboration trees it is
;; built from (`eglot-trx-stratalsp-dump-trees'), with the positions
;; they mention as buttons to the source.
;;
;; The commands are in `eglot-trx-stratalsp-command-map'.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'jsonrpc)
(require 'outline)
(require 'eglot-trx)

(defgroup eglot-trx-stratalsp nil
  "Extensions of eglot-trx for the Strata Core language server."
  :group 'eglot-trx
  :prefix "eglot-trx-stratalsp-")

(defconst eglot-trx-stratalsp--server-names '("stratalsp")
  "The names stratalsp reports in its serverInfo.")

(defconst eglot-trx-stratalsp--program "stratalsp"
  "The name of the stratalsp executable.")

(defun eglot-trx-stratalsp--server-p (server)
  "Non-nil if SERVER is stratalsp, judging by its command line."
  (eglot-trx-server-command-p server eglot-trx-stratalsp--program))

;;;; stratalsp/heap-api

(defcustom eglot-trx-stratalsp-heap-api 'auto
  "Whether stratalsp elaborates Core's opt-in heap API.
`auto' lets the server decide for each file: the heap API is enabled
for a file that mentions one of its types (Heap, Ref, Field,
FieldId, Tag, Locs) or their operations.  t always enables it, like
the --heap-api option of the strata command; nil never does.

Sent as the heapApi initialization option where the
`stratalsp/heap-api' extension is enabled, so restart a running
server (\\[eglot-reconnect]) after changing it.  A :heapApi of your
own in the server's :initializationOptions wins."
  :type '(choice (const :tag "Per file, when the file uses it" auto)
                 (const :tag "Always" t)
                 (const :tag "Never" nil))
  :group 'eglot-trx-stratalsp)

(defun eglot-trx-stratalsp--heap-api-init-options (server)
  "Return the heapApi initialization option for SERVER, if stratalsp."
  (when (and (not (eq eglot-trx-stratalsp-heap-api 'auto))
             (eglot-trx-stratalsp--server-p server))
    `(:heapApi ,(if eglot-trx-stratalsp-heap-api t :json-false))))

(eglot-trx-define-extension stratalsp/heap-api
  "Choose whether to elaborate the heap API (`eglot-trx-stratalsp-heap-api')."
  :servers eglot-trx-stratalsp--server-names
  :server-p #'eglot-trx-stratalsp--server-p
  :init-options #'eglot-trx-stratalsp--heap-api-init-options)

;;;; stratalsp/debug

(declare-function eglot-trx-sandbox-server-profile "eglot-trx-sandbox-eglot")
(declare-function eglot-trx-sandbox-tool-command "eglot-trx-sandbox-eglot")

(defun eglot-trx-stratalsp--executable (server)
  "Return the stratalsp executable SERVER runs.
Fall back to the one on the variable `exec-path'."
  (or (cl-find-if (lambda (arg)
                    (and (stringp arg)
                         (equal (file-name-nondirectory arg)
                                eglot-trx-stratalsp--program)))
                  (eglot-trx-server-command server))
      (executable-find eglot-trx-stratalsp--program)
      (user-error "Cannot find the %s executable"
                  eglot-trx-stratalsp--program)))

(defun eglot-trx-stratalsp--run (program option source done)
  "Run PROGRAM OPTION FILE, with FILE the text of SOURCE; return the process.
SOURCE is a buffer; its whole text is written to a temporary file,
so unsaved changes are included.  When the process ends, call DONE
with it and its output, a string, also if it failed or was killed."
  (let ((file (make-temp-file "eglot-trx-stratalsp" nil ".core.st"))
        (output (generate-new-buffer " *eglot-trx stratalsp*" t)))
    (cl-flet ((clean-up ()
                (ignore-errors (delete-file file))
                (kill-buffer output)))
      (condition-case err
          (progn
            (with-current-buffer source
              (save-restriction
                (widen)
                (let ((coding-system-for-write 'utf-8-unix))
                  (write-region nil nil file nil 'silent))))
            (make-process
             :name "eglot-trx-stratalsp"
             :buffer output
             :command
             (let ((command (list program option file)))
               ;; Unless the server is not to be in a sandbox, either.
               (if (and (bound-and-true-p eglot-trx-sandbox-mode)
                        (eglot-trx-sandbox-server-profile command))
                   (eglot-trx-sandbox-tool-command
                    'eglot-trx-stratalsp-dump command)
                 command))
             :coding 'utf-8-unix
             :connection-type 'pipe
             :noquery t
             :sentinel
             (lambda (process _event)
               (unless (process-live-p process)
                 (let ((text (if (buffer-live-p output)
                                 (with-current-buffer output (buffer-string))
                               "")))
                   (clean-up)
                   (funcall done process text))))))
        (error (clean-up)
               (signal (car err) (cdr err)))))))

(define-button-type 'eglot-trx-stratalsp-position
  'action #'eglot-trx-stratalsp--visit-position
  'follow-link t
  'help-echo "mouse-2, RET: show in source")

(defun eglot-trx-stratalsp--position-point (source line col)
  "Return the point of 1-based LINE and COL in buffer SOURCE.
COL counts in the server's position encoding."
  (with-current-buffer source
    (save-excursion
      (eglot--lsp-position-to-point
       (list :line (1- line) :character (1- col))))))

(defun eglot-trx-stratalsp--visit-position (button)
  "Show the source position of BUTTON."
  (let ((source (button-get button 'source)))
    (unless (buffer-live-p source) (user-error "Source buffer is gone"))
    (let ((pos (eglot-trx-stratalsp--position-point
                source (button-get button 'line) (button-get button 'col))))
      (pop-to-buffer source)
      (unless (<= (point-min) pos (point-max)) (widen))
      (goto-char pos))))

(defconst eglot-trx-stratalsp--position-regexp
  "\\_<\\([0-9]+\\):\\([0-9]+\\)\\_>"
  "Regexp matching a LINE:COLUMN position in the output of the dumps.")

(defun eglot-trx-stratalsp--in-code-p ()
  "Non-nil if point is in a `quoted' excerpt of source on its line."
  (cl-oddp (cl-count ?` (buffer-substring (line-beginning-position) (point)))))

(defun eglot-trx-stratalsp--buttonize (source)
  "Make the positions of the current buffer buttons to buffer SOURCE.
Positions in excerpts of source code, between backquotes, are left
alone."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward eglot-trx-stratalsp--position-regexp nil t)
      (unless (save-excursion (goto-char (match-beginning 0))
                              (eglot-trx-stratalsp--in-code-p))
        (make-text-button (match-beginning 0) (match-end 0)
                          'type 'eglot-trx-stratalsp-position
                          'source source
                          'line (string-to-number (match-string 1))
                          'col (string-to-number (match-string 2)))))))

(defun eglot-trx-stratalsp--line-position ()
  "Return the (LINE . COL) at the start of the current line, or nil.
That is the position the line of a dump describes, after its
indentation."
  (save-excursion
    (back-to-indentation)
    (when (looking-at eglot-trx-stratalsp--position-regexp)
      (cons (string-to-number (match-string 1))
            (string-to-number (match-string 2))))))

(defun eglot-trx-stratalsp--position<= (a b)
  "Non-nil if the (LINE . COL) A is not after B."
  (or (< (car a) (car b))
      (and (= (car a) (car b)) (<= (cdr a) (cdr b)))))

(defun eglot-trx-stratalsp--goto-entry (target beg end)
  "Go to the line between BEG and END closest before TARGET.
That is the line describing the greatest position not after TARGET, a
\(LINE . COL); of several, the last (in a tree, the innermost node).
Synthetic nodes, such as inferred types, have position 1:1, so the
last line before TARGET would not do.  Stay at BEG if there is none."
  (goto-char beg)
  (let (found best)
    (while (< (point) end)
      (when-let* ((pos (eglot-trx-stratalsp--line-position))
                  ((eglot-trx-stratalsp--position<= pos target))
                  ((or (null best)
                       (eglot-trx-stratalsp--position<= best pos))))
        (setq found (line-beginning-position)
              best pos))
      (forward-line 1))
    (goto-char (or found beg))))

(defvar-local eglot-trx-stratalsp--dump nil
  "The (SOURCE PROGRAM OPTION) the current dump buffer shows.")

(defvar-local eglot-trx-stratalsp--process nil
  "The process whose output the current dump buffer is to show, or nil.")

(defvar-local eglot-trx-stratalsp--filled nil
  "Non-nil if the current dump buffer shows a dump, maybe an older one.")

(defun eglot-trx-stratalsp--dump-outline-level ()
  "Return the outline level of the current heading of a dump."
  (if (looking-at "== ")
      1
    ;; Below the sections; trees are indented by two spaces per level.
    (+ 2 (/ (current-indentation) 2))))

(define-derived-mode eglot-trx-stratalsp-dump-mode special-mode
  "Strata-Dump"
  "Mode of the buffers showing stratalsp's analysis or elaboration trees.
Positions are buttons that show the source; \\[revert-buffer] runs
the dump again.  Sections, and subtrees of the elaboration trees, can
be folded with `outline-minor-mode'.

\\{eglot-trx-stratalsp-dump-mode-map}"
  (setq-local revert-buffer-function #'eglot-trx-stratalsp--revert)
  (setq-local outline-regexp "== \\| *[0-9]")
  (setq-local outline-level #'eglot-trx-stratalsp--dump-outline-level)
  (add-hook 'kill-buffer-hook #'eglot-trx-stratalsp--cancel nil t)
  (setq truncate-lines t))

(defun eglot-trx-stratalsp--section (name)
  "Return the (BEG . END) of the section NAME of an analysis dump, or nil."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward (format "^== %s\\b.*\n" (regexp-quote name))
                             nil t)
      (cons (point)
            (if (re-search-forward "^== " nil t)
                (match-beginning 0)
              (point-max))))))

(defun eglot-trx-stratalsp--cancel ()
  "Kill the process of the current dump buffer, if any."
  (when-let* ((process eglot-trx-stratalsp--process))
    ;; First, so that its end is ignored.
    (setq eglot-trx-stratalsp--process nil)
    (delete-process process)))

(defun eglot-trx-stratalsp--fill (source output target)
  "Show OUTPUT, a dump of the buffer SOURCE, in the current buffer.
TARGET is where to go: ((LINE . COL) . SECTION), to the entry of that
source position in SECTION (nil for the whole dump), or nil, to stay
on the same line."
  (let ((line (line-number-at-pos))
        (windows (mapcar (lambda (window)
                           (cons window
                                 (line-number-at-pos (window-point window))))
                         (get-buffer-window-list nil nil t)))
        (inhibit-read-only t))
    (erase-buffer)
    (insert output)
    (eglot-trx-stratalsp--buttonize source)
    (cl-flet ((go-to (line)
                (if target
                    (let ((range (or (and (cdr target)
                                          (eglot-trx-stratalsp--section
                                           (cdr target)))
                                     (cons (point-min) (point-max)))))
                      (eglot-trx-stratalsp--goto-entry
                       (car target) (car range) (cdr range)))
                  (goto-char (point-min))
                  (forward-line (1- line)))
                (point)))
      (pcase-dolist (`(,window . ,line) windows)
        (set-window-point window (go-to line)))
      (go-to line))))

(defun eglot-trx-stratalsp--finish (process output target)
  "Show OUTPUT, that of the ended PROCESS, in the current dump buffer.
TARGET is as for `eglot-trx-stratalsp--fill'.  If PROCESS failed, say
so, and keep the dump shown, if any."
  (setq eglot-trx-stratalsp--process nil
        mode-line-process nil)
  (force-mode-line-update)
  (pcase-let ((`(,source ,program ,option) eglot-trx-stratalsp--dump)
              (status (process-exit-status process)))
    (if (eql status 0)
        (progn
          (eglot-trx-stratalsp--fill source output target)
          (setq eglot-trx-stratalsp--filled t))
      (let ((text (format "%s %s failed (%s): %s" program option status
                          (string-trim output)))
            (inhibit-read-only t))
        (unless eglot-trx-stratalsp--filled
          (erase-buffer)
          (insert text "\n"))
        (message "%s" text)))))

(defun eglot-trx-stratalsp--start (source program option target)
  "Show the dump OPTION of PROGRAM for SOURCE in the current buffer.
This does not wait: until the dump is ready, the buffer keeps its
text.  A dump it is waiting for is abandoned.  TARGET is as for
`eglot-trx-stratalsp--fill'."
  (eglot-trx-stratalsp--cancel)
  (unless (derived-mode-p 'eglot-trx-stratalsp-dump-mode)
    (eglot-trx-stratalsp-dump-mode))
  (setq eglot-trx-stratalsp--dump (list source program option))
  (let ((buffer (current-buffer)))
    (setq eglot-trx-stratalsp--process
          (eglot-trx-stratalsp--run
           program option source
           (lambda (process output)
             (when (and (buffer-live-p buffer)
                        (eq process (buffer-local-value
                                     'eglot-trx-stratalsp--process buffer)))
               (with-current-buffer buffer
                 (eglot-trx-stratalsp--finish process output target)))))))
  (setq mode-line-process ":run")
  (unless eglot-trx-stratalsp--filled
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "Running %s %s...\n" program option)))))

(defun eglot-trx-stratalsp--revert (&rest _)
  "Run the dump of the current buffer again, without waiting for it."
  (pcase-let ((`(,source ,program ,option) eglot-trx-stratalsp--dump))
    (unless (buffer-live-p source) (user-error "Source buffer is gone"))
    (eglot-trx-stratalsp--start source program option nil)))

(defun eglot-trx-stratalsp--show-dump (option what section)
  "Show the dump OPTION of the current buffer, described as WHAT.
Once it is ready, go to the entry of point in the dump: the last one,
in SECTION of an analysis if SECTION is non-nil, describing a position
at or before point.  Return the buffer of the dump."
  (let* ((source (current-buffer))
         (program (eglot-trx-stratalsp--executable
                   (eglot--current-server-or-lose)))
         (lsp (eglot--pos-to-lsp-position))
         (here (cons (1+ (plist-get lsp :line))
                     (1+ (plist-get lsp :character))))
         (buf (get-buffer-create
               (format "*stratalsp %s: %s*" what (buffer-name source)))))
    (with-current-buffer buf
      (eglot-trx-stratalsp--start source program option (cons here section)))
    (display-buffer buf)
    buf))

(defun eglot-trx-stratalsp-dump ()
  "Show stratalsp's analysis of the current buffer.
It lists the diagnostics, the symbols (with where they are defined,
the definition of their type, and their hover text), the types of
expressions, the outline and the calls of the file.  Point is put on
the symbol at or before point.  Unsaved changes are included.

The analysis is that of the command line, which decides whether to
elaborate the heap API by itself, whatever the server was told."
  (interactive)
  (eglot-trx-require-active 'stratalsp/debug)
  (eglot-trx-stratalsp--show-dump "--dump" "analysis" "symbols"))

(defun eglot-trx-stratalsp-dump-trees ()
  "Show the DDM elaboration trees of the current buffer.
These are what stratalsp's analysis is built from: one tree per
command, each node with its position and the sizes of its typing
contexts.  Point is put on the last node starting at or before point.
Unsaved changes are included."
  (interactive)
  (eglot-trx-require-active 'stratalsp/debug)
  (eglot-trx-stratalsp--show-dump "--dump-trees" "trees" nil))

(eglot-trx-define-extension stratalsp/debug
  "Show stratalsp's analysis and DDM elaboration trees of the buffer."
  :servers eglot-trx-stratalsp--server-names
  :server-p #'eglot-trx-stratalsp--server-p)

;;;; Keymap

(defvar-keymap eglot-trx-stratalsp-command-map
  :doc "Keymap for eglot-trx's stratalsp commands.
Not bound by default; e.g.
  (keymap-set eglot-trx-command-map \"S\" \\='eglot-trx-stratalsp-command-map)"
  "d" #'eglot-trx-stratalsp-dump
  "t" #'eglot-trx-stratalsp-dump-trees)
(fset 'eglot-trx-stratalsp-command-map eglot-trx-stratalsp-command-map)

(provide 'eglot-trx-stratalsp)
;;; eglot-trx-stratalsp.el ends here
