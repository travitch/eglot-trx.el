;;; eglot-trx-ignores-eglot.el --- The ignores extension for eglot-trx  -*- lexical-binding: t; -*-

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

;; The `ignores' extension keeps the directories eglot-trx-ignores.el
;; computes out of Eglot's file watches (workspace/didChangeWatchedFiles)
;; and of workspace diagnostics.
;;
;; Eglot chooses the directories to watch with `project-files' when a
;; server registers watchers, which `eglot-trx-ignores-mode' already
;; filters.  But it then watches every directory created later (as
;; target/ is by the first build), and lists directories outside the
;; project root with find.  So, while Eglot sets up watches, the
;; callbacks it gives `file-notify-add-watch' are recorded, and an
;; advice of `file-notify-add-watch' declines to watch ignored
;; directories for them, and drops their events about ignored files.
;;
;; Language servers' own exclusion settings are set by the
;; server-specific SERVER/ignores extensions, with the helpers below.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'filenotify)
(require 'eglot-trx)
(require 'eglot-trx-ignores)

(defun eglot-trx-ignores-server-ignored-p (server file)
  "Non-nil if FILE is ignored in the project of SERVER.
Only if the `ignores' extension is enabled for SERVER.  FILE is an
absolute file name; directory names must end in a slash."
  (and (eglot-trx-enabled-for-server-p 'ignores server)
       (let* ((project (eglot--project server))
              (file (expand-file-name file))
              (root (eglot-trx-ignores--root project))
              (true (file-name-as-directory (eglot--trueroot server))))
         (or (eglot-trx-ignores-ignored-p project file)
             ;; Eglot may report files under the true name of the root.
             (and (not (equal root true))
                  (string-prefix-p true file)
                  (eglot-trx-ignores-ignored-p
                   project (concat root (substring file (length true)))))))))

;;;; File watches

(defvar eglot-trx-ignores--watch-callbacks
  (make-hash-table :test #'eq :weakness 'key)
  "Map the callbacks of Eglot's file watches to their server.")

(defvar eglot-trx-ignores--watching nil
  "The server whose file watches Eglot is setting up, or nil.")

(defun eglot-trx-ignores--watch-globs-advice (orig server &rest args)
  "Around advice for `eglot--watch-globs'.
Call ORIG with SERVER and ARGS, recording SERVER's watch callbacks."
  (if (eglot-trx-enabled-for-server-p 'ignores server)
      (let ((eglot-trx-ignores--watching server))
        (unwind-protect (apply orig server args)
          ;; Ignored directories are left out of the watch list.
          (let ((id (car args))
                (table (eglot--file-watches server)))
            (when (gethash id table)
              (puthash id (delq nil (gethash id table)) table)))))
    (apply orig server args)))

(defun eglot-trx-ignores--filter-event (server callback event)
  "Pass file notification EVENT to CALLBACK, unless about ignored files.
The files are those ignored in the project of SERVER.  A rename
between an ignored and a watched file is passed as a deletion or a
creation."
  (pcase-let* ((`(,desc ,action ,file ,file1) event)
               ;; What ignores a file name also ignores it as a
               ;; directory name, so the file is only looked at when
               ;; only patterns for directories match.
               (ignored (lambda (f)
                          (and f
                               (or (eglot-trx-ignores-server-ignored-p server f)
                                   (and (eglot-trx-ignores-server-ignored-p
                                         server (file-name-as-directory f))
                                        (file-directory-p f)))))))
    (if (eq action 'renamed)
        (let ((from (funcall ignored file))
              (to (funcall ignored file1)))
          (cond ((and from to))
                (from (funcall callback (list desc 'created file1)))
                (to (funcall callback (list desc 'deleted file)))
                (t (funcall callback event))))
      (unless (funcall ignored file)
        (funcall callback event)))))

(defun eglot-trx-ignores--add-watch-advice (orig file flags callback)
  "Around advice for `file-notify-add-watch'.
Call ORIG with FILE, FLAGS and CALLBACK.  For the callbacks of Eglot's
file watches, do not watch ignored directories, and drop events about
ignored files."
  (when eglot-trx-ignores--watching
    (puthash callback eglot-trx-ignores--watching
             eglot-trx-ignores--watch-callbacks))
  (if-let* ((server (gethash callback eglot-trx-ignores--watch-callbacks)))
      (unless (eglot-trx-ignores-server-ignored-p
               server (file-name-as-directory file))
        (funcall orig file flags
                 (lambda (event)
                   (eglot-trx-ignores--filter-event server callback event))))
    (funcall orig file flags callback)))

;;;; Server settings

(defun eglot-trx-ignores-server-patterns (server)
  "Return the ignore patterns of the project of SERVER, for its settings.
A list of (ANCHORED . GLOB): GLOB is relative to the project root if
ANCHORED is non-nil, else it matches anywhere.  A GLOB ending in /
only matches directories."
  (cl-loop for p in (eglot-trx-ignores-for (eglot--project server))
           collect (if (string-prefix-p "./" p)
                       (cons t (substring p 2))
                     (cons nil p))))

(defun eglot-trx-ignores--signal-servers ()
  "Send servers with ignores extensions their updated settings."
  (dolist (server (cl-loop for servers being the hash-values
                           of eglot--servers-by-project
                           append servers))
    (when (and (jsonrpc-running-p server)
               (cl-some (lambda (name)
                          (and (string-match-p "\\(\\`\\|/\\)ignores\\'"
                                               (symbol-name name))
                               (eglot-trx-enabled-for-server-p name server)))
                        (eglot-trx--extensions-for-modes
                         (eglot--major-modes server))))
      (ignore-errors (eglot-signal-didChangeConfiguration server)))))

;;;; The extension

(defun eglot-trx-ignores--setup ()
  "Install the advice of the `ignores' extension."
  (advice-add 'eglot--watch-globs :around
              #'eglot-trx-ignores--watch-globs-advice)
  (advice-add 'file-notify-add-watch :around
              #'eglot-trx-ignores--add-watch-advice)
  (add-hook 'eglot-trx-ignores-refresh-hook
            #'eglot-trx-ignores--signal-servers))

(defun eglot-trx-ignores--teardown ()
  "Remove the advice of the `ignores' extension."
  (advice-remove 'eglot--watch-globs #'eglot-trx-ignores--watch-globs-advice)
  (advice-remove 'file-notify-add-watch #'eglot-trx-ignores--add-watch-advice)
  (remove-hook 'eglot-trx-ignores-refresh-hook
               #'eglot-trx-ignores--signal-servers))

(eglot-trx-define-extension ignores
  "Skip ignored directories in file watches and workspace diagnostics."
  :setup #'eglot-trx-ignores--setup
  :teardown #'eglot-trx-ignores--teardown)

(provide 'eglot-trx-ignores-eglot)
;;; eglot-trx-ignores-eglot.el ends here
