;;; eglot-trx-rename.el --- Let the server update code when files move  -*- lexical-binding: t; -*-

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

;; The `will-rename' extension implements the LSP file operations
;; workspace/willRenameFiles and workspace/didRenameFiles.  Before a
;; file or directory is renamed, each interested server is asked for a
;; workspace edit (typically, updating imports of a renamed module),
;; which is applied like any other Eglot edit (see
;; `eglot-confirm-server-edits').
;;
;; Renames go through `eglot-trx-rename-file', and also through Dired
;; and Wdired when `eglot-trx-rename-advise-dired' is non-nil.
;;
;; Unlike most extensions this one acts on files rather than buffers:
;; a rename is reported to a server when `will-rename' is enabled for
;; one of the server's major modes, whether or not the file is open.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'eglot-trx)
(require 'dired-aux)

(defcustom eglot-trx-rename-advise-dired t
  "If non-nil, renames done by Dired and Wdired notify servers too.
Takes effect when the `will-rename' extension is set up."
  :type 'boolean
  :group 'eglot-trx)

(defvar eglot-trx-rename--inhibit nil
  "Non-nil while a rename is already being reported to servers.")

(defun eglot-trx-rename--glob-matcher (glob ignore-case)
  "Return a predicate matching file names against the LSP GLOB.
If IGNORE-CASE, match case-insensitively."
  (let ((pred (eglot--glob-compile (if ignore-case (downcase glob) glob)
                                   nil t)))
    (if ignore-case
        (lambda (f) (funcall pred (downcase f)))
      pred)))

(defun eglot-trx-rename--filters-match-p (filters file)
  "Non-nil if FILE matches one of the LSP FileOperationFilter FILTERS."
  (let ((dirp (file-directory-p file))
        (name (directory-file-name (expand-file-name file))))
    (cl-some
     (lambda (filter)
       (let* ((scheme (plist-get filter :scheme))
              (pattern (plist-get filter :pattern))
              (matches (plist-get pattern :matches))
              (opts (plist-get pattern :options)))
         (and (member scheme '(nil "file"))
              (pcase matches
                ("file" (not dirp))
                ("folder" dirp)
                (_ t))
              (funcall (eglot-trx-rename--glob-matcher
                        (plist-get pattern :glob)
                        (eq t (plist-get opts :ignoreCase)))
                       name))))
     filters)))

(defun eglot-trx-rename--servers (file op)
  "Return servers wanting to hear about OP for FILE.
OP is :willRename or :didRename."
  (when-let* ((proj (project-current nil (file-name-directory
                                          (directory-file-name
                                           (expand-file-name file))))))
    (cl-loop for server in (gethash proj eglot--servers-by-project)
             for filters = (eglot-trx-server-capable
                            server :workspace :fileOperations op :filters)
             when (and (jsonrpc-running-p server)
                       (eglot-trx-enabled-for-server-p 'will-rename server)
                       (eglot-trx-rename--filters-match-p filters file))
             collect server)))

(defun eglot-trx-rename--params (old new)
  "Return RenameFilesParams for renaming OLD to NEW."
  `(:files [(:oldUri ,(eglot-path-to-uri (expand-file-name old))
             :newUri ,(eglot-path-to-uri (expand-file-name new)))]))

(defun eglot-trx-rename--will (old new)
  "Ask servers for edits before OLD is renamed to NEW, and apply them.
Errors are reported but do not prevent the rename."
  (dolist (server (eglot-trx-rename--servers old :willRename))
    (condition-case err
        (when-let* ((edit (jsonrpc-request
                           server :workspace/willRenameFiles
                           (eglot-trx-rename--params old new))))
          (eglot--apply-workspace-edit server edit 'eglot-trx-rename-file))
      (error (message "eglot-trx: willRenameFiles failed for %s: %s"
                      (jsonrpc-name server) (error-message-string err))))))

(defun eglot-trx-rename--did (old new)
  "Tell servers that OLD has been renamed to NEW."
  (dolist (server (eglot-trx-rename--servers new :didRename))
    (jsonrpc-notify server :workspace/didRenameFiles
                    (eglot-trx-rename--params old new))))

(defun eglot-trx-rename--around-dired (orig file newname &rest args)
  "Around advice for `dired-rename-file' (ORIG).
Report the rename of FILE to NEWNAME to servers.  ARGS are passed on."
  (if eglot-trx-rename--inhibit
      (apply orig file newname args)
    (let ((eglot-trx-rename--inhibit t))
      (eglot-trx-rename--will file newname)
      (prog1 (apply orig file newname args)
        (eglot-trx-rename--did file newname)))))

(defun eglot-trx-rename-file (file newname)
  "Rename FILE to NEWNAME, letting language servers update references.
Interactively, FILE is the current buffer's file or the file at point
in Dired.  Buffers visiting FILE (or files under it, for a directory)
follow the rename."
  (interactive
   (let ((file (or (and (derived-mode-p 'dired-mode) (dired-get-filename))
                   buffer-file-name
                   (user-error "No file to rename"))))
     (list file (read-file-name (format "Rename %s to: "
                                        (file-name-nondirectory file))
                                (file-name-directory file)))))
  (when (directory-name-p newname)
    (setq newname (expand-file-name (file-name-nondirectory
                                     (directory-file-name file))
                                    newname)))
  (let ((eglot-trx-rename--inhibit t))
    (eglot-trx-rename--will file newname)
    (dired-rename-file file newname nil)
    (eglot-trx-rename--did file newname)))

(defun eglot-trx-rename--setup ()
  "Install the Dired advice if wanted."
  (when eglot-trx-rename-advise-dired
    (advice-add 'dired-rename-file :around #'eglot-trx-rename--around-dired)))

(defun eglot-trx-rename--teardown ()
  "Remove the Dired advice."
  (advice-remove 'dired-rename-file #'eglot-trx-rename--around-dired))

(eglot-trx-define-extension will-rename
  "Let the server update code (e.g. imports) when files are renamed."
  :capability '(:workspace :fileOperations)
  :setup #'eglot-trx-rename--setup
  :teardown #'eglot-trx-rename--teardown)

(provide 'eglot-trx-rename)
;;; eglot-trx-rename.el ends here
