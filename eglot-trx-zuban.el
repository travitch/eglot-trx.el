;;; eglot-trx-zuban.el --- eglot-trx extensions for the zuban language server  -*- lexical-binding: t; -*-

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

;; Extensions specific to zuban, the Python type checker and language
;; server (https://github.com/zubanls/zuban).  This file is loaded
;; automatically when a `zuban/...' extension is enabled.
;;
;; `zuban/workspace-diagnostics' starts zuban in workspace diagnostic
;; mode, which the generic `workspace-diagnostics' extension needs: by
;; default zuban only checks open files and does not advertise
;; workspace diagnostics.  The server must be restarted for this to
;; take effect.
;;
;; `zuban/status' provides `eglot-trx-zuban-status', which shows
;; zuban's version, its mode (default or mypy), whether type checking
;; is enabled, and why errors in the current file are ignored, if they
;; are.

;;; Code:

(require 'eglot)
(require 'eglot-trx)

;;;; zuban/workspace-diagnostics

(defun eglot-trx-zuban--workspace-init-options (server)
  "Ask zuban (if SERVER is zuban) to check every file in the workspace."
  (when (eglot-trx-server-command-p server "zuban")
    '(:diagnosticMode "workspace")))

(eglot-trx-define-extension zuban/workspace-diagnostics
  "Start zuban with diagnosticMode \"workspace\" (for `workspace-diagnostics')."
  :servers '("zuban")
  :init-options #'eglot-trx-zuban--workspace-init-options)

;;;; zuban/status

(defun eglot-trx-zuban--format-status (status)
  "Return a description of STATUS, a zuban/textDocument/status result."
  (let ((reason (plist-get status :fileErrorsIgnoredReason)))
    (format "Zuban %s\nExecutable: %s\nMode: %s\nType checking: %s\n\
Errors in this file: %s\n"
            (plist-get status :zubanVersion)
            (plist-get status :zubanPath)
            (plist-get status :mode)
            (if (eq (plist-get status :typeCheckingEnabled) t)
                "enabled"
              "disabled")
            (if (stringp reason)
                (concat "ignored\n  " reason)
              "reported"))))

(defun eglot-trx-zuban-status ()
  "Show zuban's status for the current file.
This includes zuban's version and mode, whether type checking is
enabled, and why errors in the file are ignored, if they are."
  (interactive)
  (eglot-trx-require-active 'zuban/status)
  (let* ((file (buffer-name))
         (status (eglot--request (eglot--current-server-or-lose)
                                 :zuban/textDocument/status
                                 (eglot--TextDocumentIdentifier))))
    (with-help-window "*zuban status*"
      (princ (format "File: %s\n" file))
      (princ (eglot-trx-zuban--format-status status)))))

(eglot-trx-define-extension zuban/status
  "Command `eglot-trx-zuban-status' showing zuban's mode and file status."
  :servers '("zuban"))

(provide 'eglot-trx-zuban)
;;; eglot-trx-zuban.el ends here
