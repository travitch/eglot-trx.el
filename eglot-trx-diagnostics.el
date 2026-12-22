;;; eglot-trx-diagnostics.el --- Workspace diagnostics and rule docs  -*- lexical-binding: t; -*-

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

;; Three extensions:
;;
;; `workspace-diagnostics' asks the server for diagnostics of every
;; file in the project (workspace/diagnostic), not just open ones, and
;; shows them with `flymake-show-project-diagnostics'.  Eglot keeps
;; handling open buffers itself.
;;
;; `diagnostic-docs' advertises support for diagnostic code
;; descriptions and provides `eglot-trx-browse-diagnostic-docs', which
;; opens the documentation link a server attaches to a diagnostic
;; (e.g. https://ty.dev/rules#unresolved-reference).
;;
;; `diagnostic-refresh' handles workspace/diagnostic/refresh, which
;; Eglot ignores: servers send it when diagnostics they gave before
;; are out of date (e.g. rust-analyzer once it has indexed the
;; project), and the diagnostics of open buffers are pulled again.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'flymake)
(require 'eglot-trx)

;;;; workspace-diagnostics

(defcustom eglot-trx-workspace-diagnostics-on-save nil
  "If non-nil, refresh workspace diagnostics after saving a buffer."
  :type 'boolean
  :group 'eglot-trx)

(defun eglot-trx-diagnostics--server-key-p (key server)
  "Non-nil if `flymake-list-only-diagnostics' KEY belongs to SERVER."
  (eq server (get-text-property 0 'eglot--server key)))

(defun eglot-trx-diagnostics--to-flymake (path diags)
  "Convert LSP DIAGS (a vector) for unvisited file PATH to Flymake ones."
  (cl-loop
   for d across diags
   for start = (plist-get (plist-get d :range) :start)
   collect (flymake-make-diagnostic
            path
            (cons (1+ (plist-get start :line))
                  (1+ (plist-get start :character)))
            nil
            (eglot--flymake-diag-type (plist-get d :severity))
            (list (plist-get d :source) (plist-get d :code)
                  (plist-get d :message))
            `((eglot-lsp-diag . ,d)))))

(declare-function eglot-trx-ignores-server-ignored-p "eglot-trx-ignores-eglot"
                  (server file))

(defun eglot-trx-diagnostics--store (server reports)
  "Store workspace diagnostic REPORTS from SERVER for Flymake.
Diagnostics for files visited in a buffer managed by SERVER are left
to Eglot, and those for files the `ignores' extension ignores are
dropped.  Return the number of diagnostics stored."
  (let ((old (cl-remove-if-not
              (lambda (e) (eglot-trx-diagnostics--server-key-p (car e) server))
              flymake-list-only-diagnostics))
        (new nil)
        (count 0))
    (cl-loop
     for report across reports
     for path = (expand-file-name (eglot-uri-to-path (plist-get report :uri)))
     unless (or (eglot--find-buffer-visiting server path)
                (and (fboundp 'eglot-trx-ignores-server-ignored-p)
                     (eglot-trx-ignores-server-ignored-p server path)))
     do (pcase (plist-get report :kind)
          ("full"
           (let ((diags (plist-get report :items)))
             (when (cl-plusp (length diags))
               (cl-incf count (length diags))
               (push (cons (propertize path 'eglot--server server)
                           (eglot-trx-diagnostics--to-flymake path diags))
                     new))))
          ("unchanged"
           (when-let* ((e (assoc path old)))
             (cl-incf count (length (cdr e)))
             (push e new)))))
    (setq flymake-list-only-diagnostics
          (nconc new (cl-set-difference flymake-list-only-diagnostics old)))
    count))

(defcustom eglot-trx-workspace-diagnostics-timeout 60
  "Seconds to wait for a workspace/diagnostic response."
  :type 'number
  :group 'eglot-trx)

(defvar eglot-trx-diagnostics--pending nil
  "Servers with a workspace/diagnostic request in flight.")

(defun eglot-trx-diagnostics--refresh (server &optional show)
  "Request workspace diagnostics from SERVER asynchronously.
If SHOW, display them with `flymake-show-project-diagnostics' once
they arrive and report problems; otherwise work silently.  The buffer
current at call time determines the project shown.  Do nothing if a
request to SERVER is already in flight."
  (if (memq server eglot-trx-diagnostics--pending)
      (when show (message "eglot-trx: workspace diagnostics already requested"))
    (push server eglot-trx-diagnostics--pending)
    (let ((buffer (current-buffer))
          (identifier (plist-get (eglot-trx-server-capable
                                  server :diagnosticProvider)
                                 :identifier)))
      (cl-flet ((done () (setq eglot-trx-diagnostics--pending
                               (delq server eglot-trx-diagnostics--pending))))
        (jsonrpc-async-request
         server :workspace/diagnostic
         `(,@(and identifier `(:identifier ,identifier))
           :previousResultIds [])
         :success-fn
         (lambda (result)
           (done)
           (let ((n (eglot-trx-diagnostics--store
                     server (plist-get result :items))))
             (when show
               (message "eglot-trx: %d diagnostic%s in unopened files"
                        n (if (= n 1) "" "s"))
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (flymake-show-project-diagnostics))))))
         :error-fn
         (lambda (err)
           (done)
           (when show
             (message "eglot-trx: workspace/diagnostic failed: %s"
                      (plist-get err :message))))
         :timeout-fn
         (lambda ()
           (done)
           (when show
             (message "eglot-trx: no workspace diagnostics after %ss.  \
The server may need configuring to check the whole workspace (for ty: \
:diagnosticMode \"workspace\")" eglot-trx-workspace-diagnostics-timeout)))
         :timeout eglot-trx-workspace-diagnostics-timeout)))))

(defun eglot-trx-workspace-diagnostics ()
  "Show diagnostics for every file in the project, including unopened ones."
  (interactive)
  (eglot-trx-require-active 'workspace-diagnostics)
  (message "eglot-trx: requesting workspace diagnostics...")
  (eglot-trx-diagnostics--refresh (eglot-current-server) t))

(defun eglot-trx-diagnostics--after-save ()
  "Refresh workspace diagnostics if so configured."
  (when (and eglot-trx-workspace-diagnostics-on-save
             (eglot-trx-active-p 'workspace-diagnostics))
    (eglot-trx-diagnostics--refresh (eglot-current-server))))

(eglot-trx-define-extension workspace-diagnostics
  "Diagnostics for all project files, via workspace/diagnostic."
  :capability '(:diagnosticProvider :workspaceDiagnostics)
  :enable (lambda ()
            (add-hook 'after-save-hook #'eglot-trx-diagnostics--after-save
                      nil t))
  :disable (lambda ()
             (remove-hook 'after-save-hook #'eglot-trx-diagnostics--after-save
                          t)))

;;;; diagnostic-docs

(defun eglot-trx-diagnostics--doc-links (diags)
  "Return an alist (LABEL . URL) of documentation links in DIAGS."
  (cl-loop
   for d in diags
   for lsp = (alist-get 'eglot-lsp-diag (flymake-diagnostic-data d))
   for href = (plist-get (plist-get lsp :codeDescription) :href)
   when href
   collect (cons (format "%s: %s"
                         (or (plist-get lsp :code) "?")
                         (flymake-diagnostic-text d))
                 href)))

(defun eglot-trx-browse-diagnostic-docs ()
  "Browse the documentation of the diagnostic at point.
Uses diagnostics at point, or else on the current line.  If several
have documentation, prompt for one."
  (interactive)
  (eglot-trx-require-active 'diagnostic-docs)
  (let* ((links (delete-dups
                 (or (eglot-trx-diagnostics--doc-links
                      (flymake-diagnostics (point)))
                     (eglot-trx-diagnostics--doc-links
                      (flymake-diagnostics (line-beginning-position)
                                           (line-end-position))))))
         (url (pcase links
                ('nil (user-error "No diagnostic documentation here"))
                (`(,one) (cdr one))
                (_ (cdr (assoc (completing-read "Documentation for: "
                                                links nil t)
                               links))))))
    (browse-url url)))

(eglot-trx-define-extension diagnostic-docs
  "Browse documentation links attached to diagnostics."
  :client-capabilities
  (lambda (_server)
    '(:textDocument (:publishDiagnostics (:codeDescriptionSupport t)))))

;;;; diagnostic-refresh

(defvar eglot-trx-diagnostics--refresh-timers nil
  "Alist of (SERVER . TIMER) for pending diagnostic refreshes.")

(defun eglot-trx-diagnostics--pull (server)
  "Pull diagnostics again from SERVER for the buffers it manages.
Only buffers whose Flymake runs Eglot's backend are considered.  If
`workspace-diagnostics' is in use, refresh those too."
  (setq eglot-trx-diagnostics--refresh-timers
        (assq-delete-all server eglot-trx-diagnostics--refresh-timers))
  (when (jsonrpc-running-p server)
    (let ((bufs (cl-loop for b in (eglot--managed-buffers server)
                         when (buffer-local-value 'eglot--flymake-report-fn b)
                         collect b)))
      ;; A pull from a buffer that has been edited also pulls for all
      ;; the server's other buffers.  Otherwise each pulls only itself.
      (if-let* ((edited (cl-find-if
                         (lambda (b)
                           (cl-plusp (buffer-local-value 'eglot--docver b)))
                         bufs)))
          (with-current-buffer edited (eglot--flymake-pull))
        (dolist (b bufs)
          (with-current-buffer b (eglot--flymake-pull)))))
    (when (eglot-trx-enabled-for-server-p 'workspace-diagnostics server)
      (eglot-trx-diagnostics--refresh server))))

(cl-defmethod eglot-handle-request
  (server (_method (eql workspace/diagnostic/refresh)))
  "Pull diagnostics again from SERVER, if `diagnostic-refresh' is enabled.
Servers often send several refreshes in a row, so the pull is
slightly delayed and they are coalesced."
  (when (and (eglot-trx-enabled-for-server-p 'diagnostic-refresh server)
             (not (assq server eglot-trx-diagnostics--refresh-timers)))
    (push (cons server (run-with-timer 0.3 nil #'eglot-trx-diagnostics--pull
                                       server))
          eglot-trx-diagnostics--refresh-timers))
  nil)

(eglot-trx-define-extension diagnostic-refresh
  "Pull diagnostics again when the server asks (workspace/diagnostic/refresh)."
  :capability '(:diagnosticProvider)
  :client-capabilities
  (lambda (_server) '(:workspace (:diagnostics (:refreshSupport t)))))

(provide 'eglot-trx-diagnostics)
;;; eglot-trx-diagnostics.el ends here
