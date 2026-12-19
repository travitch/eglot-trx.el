;;; eglot-trx-zuban-integration.el --- Integration tests against zuban  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the zuban extensions against a real zuban language server in
;; --batch, on a copy of test/fixtures/py-project.  Tests are skipped
;; when zuban is not installed.  zuban is looked up in
;; $EGLOT_TRX_ZUBAN, then PATH.
;;
;; Run with "make test-integration".

;;; Code:

(require 'ert)
(require 'eglot)
(require 'python)
(require 'eglot-trx)
(require 'eglot-trx-zuban)

(defconst eglot-trx-zuban-itest--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the fixture projects.")

(defun eglot-trx-zuban-itest--wait (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.01))
    (funcall pred)))

(defmacro eglot-trx-zuban-itest--with-project (dir &rest body)
  "Run BODY with DIR bound to a copy of the fixture, zuban managing main.py.
BODY runs in the main.py buffer.  Afterwards shut down servers, kill
buffers in the copy and delete it."
  (declare (indent 1) (debug t))
  `(let* ((zuban (or (getenv "EGLOT_TRX_ZUBAN") (executable-find "zuban")
                     (ert-skip "zuban not found")))
          (,dir (file-name-as-directory
                 (file-truename (make-temp-file "eglot-trx-zuban-itest" t))))
          (project-vc-extra-root-markers '("pyproject.toml"))
          (eglot-server-programs `((python-mode ,zuban "server")))
          (eglot-autoshutdown nil)
          (eglot-trx-extensions nil)
          (was-on eglot-trx-mode))
     (copy-directory (expand-file-name "py-project"
                                       eglot-trx-zuban-itest--fixtures)
                     ,dir nil nil t)
     (eglot-trx-enable 'python-base-mode 'workspace-diagnostics
                       'zuban/status 'zuban/workspace-diagnostics)
     (unwind-protect
         (with-current-buffer (find-file-noselect
                               (expand-file-name "main.py" ,dir))
           (python-mode)
           (apply #'eglot (eglot--guess-contact))
           (should (eglot-trx-zuban-itest--wait #'eglot-managed-p 30))
           ,@body)
       (dolist (b (buffer-list))
         (when-let* ((f (buffer-file-name b)))
           (when (string-prefix-p ,dir (file-truename f))
             (with-current-buffer b
               (when-let* ((s (eglot-current-server)))
                 (ignore-errors (eglot-shutdown s nil 5)))
               (set-buffer-modified-p nil))
             (kill-buffer b))))
       (eglot-trx-mode (if was-on 1 -1))
       (delete-directory ,dir t))))

(ert-deftest eglot-trx-zuban-itest-activation ()
  (eglot-trx-zuban-itest--with-project _dir
    (should (equal (sort (copy-sequence eglot-trx--active))
                   '(workspace-diagnostics zuban/status
                                           zuban/workspace-diagnostics)))
    (should (equal (plist-get (eglot-initialization-options
                               (eglot-current-server))
                              :diagnosticMode)
                   "workspace"))
    ;; zuban only offers workspace diagnostics in workspace mode.
    (should (eglot-trx-server-capable (eglot-current-server)
                                      :diagnosticProvider
                                      :workspaceDiagnostics))))

(ert-deftest eglot-trx-zuban-itest-status ()
  (eglot-trx-zuban-itest--with-project dir
    (eglot-trx-zuban-status)
    (with-current-buffer "*zuban status*"
      (should (string-match-p "^Zuban [0-9]" (buffer-string)))
      (should (string-match-p "^Type checking: enabled$" (buffer-string)))
      (should (string-match-p "^Errors in this file: reported$"
                              (buffer-string))))
    ;; A file that silences its own errors says so.
    (let ((ignored (expand-file-name "ignored.py" dir)))
      (with-temp-file ignored
        (insert "# mypy: ignore-errors\nx: int = \"s\"\n"))
      (with-current-buffer (find-file-noselect ignored)
        (python-mode)
        (should (eglot-trx-zuban-itest--wait #'eglot-managed-p 30))
        (eglot-trx-zuban-status)))
    (with-current-buffer "*zuban status*"
      (should (string-match-p "^File: ignored\\.py$" (buffer-string)))
      (should (string-match-p "^Errors in this file: ignored\n.*ignore-errors"
                              (buffer-string))))))

(ert-deftest eglot-trx-zuban-itest-workspace-diagnostics ()
  (eglot-trx-zuban-itest--with-project dir
    (let ((flymake-list-only-diagnostics nil)
          (other (expand-file-name "other.py" dir)))
      (eglot-trx-diagnostics--refresh (eglot-current-server))
      (should (eglot-trx-zuban-itest--wait
               (lambda () (assoc other flymake-list-only-diagnostics)) 30))
      (should (string-match-p
               "undefined_name"
               (flymake-diagnostic-text
                (cadr (assoc other flymake-list-only-diagnostics))))))))

(provide 'eglot-trx-zuban-integration)
;;; eglot-trx-zuban-integration.el ends here
