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

;;;; Servers and requests

(defcustom eglot-trx-rename-timeout 5
  "Seconds to wait for a server's edits before renaming files.
If a server takes longer, the files are renamed without its edits."
  :type 'number
  :group 'eglot-trx)

(defvar eglot-trx-rename--projects nil
  "During a rename operation, a hash table: directory to its project.")

(defun eglot-trx-rename--project (dir)
  "Return the project of directory DIR, or nil.
During a rename operation, the project of each directory is only
looked up once."
  (if (not eglot-trx-rename--projects)
      (project-current nil dir)
    (let ((known (gethash dir eglot-trx-rename--projects 'unknown)))
      (if (not (eq known 'unknown))
          known
        (puthash dir (project-current nil dir) eglot-trx-rename--projects)))))

(defun eglot-trx-rename--servers (file op)
  "Return servers wanting to hear about OP for FILE.
OP is :willRename or :didRename."
  (when-let* ((proj (eglot-trx-rename--project
                     (file-name-directory
                      (directory-file-name (expand-file-name file))))))
    (cl-loop for server in (gethash proj eglot--servers-by-project)
             for filters = (eglot-trx-server-capable
                            server :workspace :fileOperations op :filters)
             when (and (jsonrpc-running-p server)
                       (eglot-trx-enabled-for-server-p 'will-rename server)
                       (eglot-trx-rename--filters-match-p filters file))
             collect server)))

(defun eglot-trx-rename--by-server (renames op)
  "Return an alist (SERVER . RENAMES) of the servers wanting OP for RENAMES.
RENAMES is a list of (OLD . NEW); OP is :willRename, about OLD, or
:didRename, about NEW."
  (let ((alist nil))
    (dolist (rename renames)
      (dolist (server (eglot-trx-rename--servers
                       (if (eq op :willRename) (car rename) (cdr rename))
                       op))
        (push rename (alist-get server alist))))
    (mapcar (lambda (e) (cons (car e) (nreverse (cdr e)))) (nreverse alist))))

(defun eglot-trx-rename--params (renames)
  "Return RenameFilesParams for RENAMES, a list of (OLD . NEW)."
  (list :files
        (vconcat
         (mapcar (lambda (rename)
                   (list :oldUri (eglot-path-to-uri (expand-file-name (car rename)))
                         :newUri (eglot-path-to-uri (expand-file-name (cdr rename)))))
                 renames))))

(defun eglot-trx-rename--will (renames)
  "Ask servers for edits before RENAMES are done, and apply them.
RENAMES is a list of (OLD . NEW); each server is sent one request for
all of them, and waited for at most `eglot-trx-rename-timeout'
seconds.  Errors and timeouts are reported but do not prevent the
renames."
  (pcase-dolist (`(,server . ,renames)
                 (eglot-trx-rename--by-server renames :willRename))
    (condition-case err
        (when-let* ((edit (jsonrpc-request
                           server :workspace/willRenameFiles
                           (eglot-trx-rename--params renames)
                           :timeout eglot-trx-rename-timeout)))
          (eglot--apply-workspace-edit server edit 'eglot-trx-rename-file))
      (jsonrpc-error
       (if (equal (alist-get 'jsonrpc-error-message (cdr err)) "Timed out")
           (message "eglot-trx: %s sent no edits within %ss; renaming without them"
                    (jsonrpc-name server) eglot-trx-rename-timeout)
         (message "eglot-trx: willRenameFiles failed for %s: %s"
                  (jsonrpc-name server) (error-message-string err))))
      (error (message "eglot-trx: willRenameFiles failed for %s: %s"
                      (jsonrpc-name server) (error-message-string err))))))

(defun eglot-trx-rename--did (renames)
  "Tell servers that RENAMES, a list of (OLD . NEW), have been done."
  (pcase-dolist (`(,server . ,renames)
                 (eglot-trx-rename--by-server renames :didRename))
    (jsonrpc-notify server :workspace/didRenameFiles
                    (eglot-trx-rename--params renames))))

;;;; Batches

;; A Dired or Wdired operation renaming several files asks each
;; server once, for all of them, before the first is renamed, and
;; tells it once, afterwards, which have been.

(cl-defstruct (eglot-trx-rename--batch
               (:constructor eglot-trx-rename--make-batch)
               (:copier nil))
  "Renames of one operation."
  (announced (make-hash-table :test #'equal)) ; (OLD . NEW) asked about
  complete                ; non-nil if all renames were announced
  done)                   ; (OLD . NEW) done, most recent first

(defvar eglot-trx-rename--batch nil
  "The `eglot-trx-rename--batch' of the operation in progress, or nil.")

(defun eglot-trx-rename--pair (old new)
  "Return (OLD . NEW), both expanded."
  (cons (expand-file-name old) (expand-file-name new)))

(defun eglot-trx-rename--announce (batch renames)
  "Ask servers about RENAMES, a list of (OLD . NEW), as part of BATCH."
  (dolist (rename renames)
    (puthash rename t (eglot-trx-rename--batch-announced batch)))
  (when renames
    (eglot-trx-rename--will renames)))

(defmacro eglot-trx-rename--with-batch (complete renames &rest body)
  "Run BODY as one operation doing RENAMES, a list of (OLD . NEW).
Servers are asked about RENAMES first.  If COMPLETE, renames not in
RENAMES that BODY does (intermediate steps) are not reported.  Return
the value of BODY.  Unless COMPLETE, servers are told the renames
done afterwards."
  (declare (indent 2) (debug t))
  (let ((batch (make-symbol "batch")))
    `(let* ((eglot-trx-rename--projects (make-hash-table :test #'equal))
            (,batch (eglot-trx-rename--make-batch :complete ,complete))
            (eglot-trx-rename--batch ,batch))
       (eglot-trx-rename--announce ,batch ,renames)
       (unwind-protect
           (progn ,@body)
         (unless ,complete
           (eglot-trx-rename--did
            (reverse (eglot-trx-rename--batch-done ,batch))))))))

(defun eglot-trx-rename--planned (fn-list name-constructor)
  "Return the renames that `dired-create-files' will do, or nil.
FN-LIST and NAME-CONSTRUCTOR are its arguments.  Return nil if
NAME-CONSTRUCTOR asks the user, since it is to be called again.  Files
whose new name exists are left out, as the user is asked whether to
overwrite them."
  (catch 'eglot-trx-rename--asks
    (cl-letf* ((asks (lambda (&rest _) (throw 'eglot-trx-rename--asks nil)))
               ((symbol-function 'dired-query) asks)
               ((symbol-function 'y-or-n-p) asks)
               ((symbol-function 'yes-or-no-p) asks))
      (condition-case nil
          (cl-loop for from in fn-list
                   for to = (funcall name-constructor from)
                   when (and to (not (equal to from)) (not (file-exists-p to)))
                   collect (eglot-trx-rename--pair from to))
        (error nil)))))

(defun eglot-trx-rename--around-create-files
    (orig file-creator operation fn-list name-constructor &rest args)
  "Around advice for `dired-create-files' (ORIG).
When FILE-CREATOR is `dired-rename-file', ask servers about the
renames of FN-LIST, named by NAME-CONSTRUCTOR, all at once.  OPERATION
and ARGS are passed on."
  (if (or (not (eq file-creator 'dired-rename-file))
          eglot-trx-rename--inhibit eglot-trx-rename--batch)
      (apply orig file-creator operation fn-list name-constructor args)
    (eglot-trx-rename--with-batch nil
        (eglot-trx-rename--planned fn-list name-constructor)
      (apply orig file-creator operation fn-list name-constructor args))))

(defvar wdired-use-interactive-rename)

(defun eglot-trx-rename--around-wdired (orig renames)
  "Around advice for `wdired-do-renames' (ORIG).
Ask servers about RENAMES, a list of (OLD . NEW), all at once."
  (if (or eglot-trx-rename--inhibit eglot-trx-rename--batch
          ;; The user may decline some.
          (bound-and-true-p wdired-use-interactive-rename))
      (funcall orig renames)
    (let ((pairs (mapcar (lambda (r) (eglot-trx-rename--pair (car r) (cdr r)))
                         renames)))
      (eglot-trx-rename--with-batch t pairs
        (let ((result (funcall orig renames)))
          ;; The value is (ERRORS . NEW-NAMES-RENAMED-TO).
          (let ((succeeded (mapcar #'expand-file-name (cdr-safe result))))
            (eglot-trx-rename--did
             (cl-remove-if-not (lambda (p) (member (cdr p) succeeded))
                               pairs)))
          result)))))

(defun eglot-trx-rename--around-dired (orig file newname &rest args)
  "Around advice for `dired-rename-file' (ORIG).
Report the rename of FILE to NEWNAME to servers, unless the operation
it is part of has.  ARGS are passed on."
  (cond
   (eglot-trx-rename--inhibit
    (apply orig file newname args))
   (eglot-trx-rename--batch
    (let ((batch eglot-trx-rename--batch)
          (pair (eglot-trx-rename--pair file newname)))
      (unless (or (gethash pair (eglot-trx-rename--batch-announced batch))
                  (eglot-trx-rename--batch-complete batch))
        (eglot-trx-rename--announce batch (list pair)))
      (let ((eglot-trx-rename--inhibit t))
        (prog1 (apply orig file newname args)
          (push pair (eglot-trx-rename--batch-done batch))))))
   (t
    (let ((eglot-trx-rename--inhibit t)
          (renames (list (cons file newname))))
      (eglot-trx-rename--will renames)
      (prog1 (apply orig file newname args)
        (eglot-trx-rename--did renames))))))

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
  (let ((eglot-trx-rename--inhibit t)
        (renames (list (cons file newname))))
    (eglot-trx-rename--will renames)
    (dired-rename-file file newname nil)
    (eglot-trx-rename--did renames)))

(defun eglot-trx-rename--setup ()
  "Install the Dired advice if wanted."
  (when eglot-trx-rename-advise-dired
    (advice-add 'dired-rename-file :around #'eglot-trx-rename--around-dired)
    (advice-add 'dired-create-files :around
                #'eglot-trx-rename--around-create-files)
    (advice-add 'wdired-do-renames :around #'eglot-trx-rename--around-wdired)))

(defun eglot-trx-rename--teardown ()
  "Remove the Dired advice."
  (advice-remove 'dired-rename-file #'eglot-trx-rename--around-dired)
  (advice-remove 'dired-create-files #'eglot-trx-rename--around-create-files)
  (advice-remove 'wdired-do-renames #'eglot-trx-rename--around-wdired))

(eglot-trx-define-extension will-rename
  "Let the server update code (e.g. imports) when files are renamed."
  :capability '(:workspace :fileOperations)
  :setup #'eglot-trx-rename--setup
  :teardown #'eglot-trx-rename--teardown)

(provide 'eglot-trx-rename)
;;; eglot-trx-rename.el ends here
