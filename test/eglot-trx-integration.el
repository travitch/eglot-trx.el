;;; eglot-trx-integration.el --- Integration tests against ty  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the extensions against a real ty language server in --batch,
;; on a copy of test/fixtures/py-project.  Tests are skipped when ty
;; is not installed.  ty is looked up in $EGLOT_TRX_TY, then PATH.
;;
;; Run with "make test-integration".

;;; Code:

(require 'ert)
(require 'eglot)
(require 'python)
(require 'eglot-trx)
(require 'eglot-trx-ty)

(defconst eglot-trx-itest--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the fixture projects.")

(defun eglot-trx-itest--ty ()
  "Return the ty executable, or nil."
  (or (getenv "EGLOT_TRX_TY") (executable-find "ty")))

(defun eglot-trx-itest--wait (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.01))
    (funcall pred)))

(defmacro eglot-trx-itest--with-project (dir &rest body)
  "Run BODY with DIR bound to a copy of the fixture, ty managing main.py.
BODY runs in the main.py buffer.  Afterwards shut down servers, kill
buffers in the copy and delete it."
  (declare (indent 1) (debug t))
  `(let* ((ty (or (eglot-trx-itest--ty) (ert-skip "ty not found")))
          (,dir (file-name-as-directory
                 (file-truename (make-temp-file "eglot-trx-itest" t))))
          (project-vc-extra-root-markers '("pyproject.toml"))
          (eglot-server-programs `((python-mode ,ty "server")))
          (eglot-confirm-server-edits nil)
          (eglot-autoshutdown nil)
          (eglot-trx-extensions nil)
          (was-on eglot-trx-mode))
     (copy-directory (expand-file-name "py-project" eglot-trx-itest--fixtures)
                     ,dir nil nil t)
     (eglot-trx-enable 'python-base-mode
                       'folding 'selection-range 'will-rename
                       'workspace-diagnostics 'diagnostic-docs
                       'ty/semantic-tokens 'ty/debug-info
                       'ty/workspace-diagnostics)
     (unwind-protect
         (with-current-buffer (find-file-noselect
                               (expand-file-name "main.py" ,dir))
           (python-mode)
           (apply #'eglot (eglot--guess-contact))
           (should (eglot-trx-itest--wait #'eglot-managed-p 30))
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

(defun eglot-trx-itest--goto (string)
  "Move point to the start of the first occurrence of STRING."
  (goto-char (point-min))
  (search-forward string)
  (goto-char (match-beginning 0)))

(ert-deftest eglot-trx-itest-activation ()
  (eglot-trx-itest--with-project _dir
    (should (equal (sort (copy-sequence eglot-trx--active))
                   '(diagnostic-docs folding selection-range
                                     ty/debug-info ty/semantic-tokens
                                     ty/workspace-diagnostics
                                     will-rename workspace-diagnostics)))
    ;; `ty/workspace-diagnostics' put ty in workspace mode at startup.
    (should (equal (plist-get (eglot-initialization-options
                               (eglot-current-server))
                              :diagnosticMode)
                   "workspace"))
    ;; `diagnostic-docs' advertises code description support.
    (should (eq t (thread-first
                    (eglot-client-capabilities (eglot-current-server))
                    (plist-get :textDocument)
                    (plist-get :publishDiagnostics)
                    (plist-get :codeDescriptionSupport))))))

(defun eglot-trx-itest--line-hidden-p (string)
  "Non-nil if the first line containing STRING is hidden."
  (save-excursion (eglot-trx-itest--goto string) (invisible-p (point))))

(ert-deftest eglot-trx-itest-folding ()
  (eglot-trx-itest--with-project _dir
    (hs-minor-mode 1)
    (should (eq hs-find-next-block-function
                #'eglot-trx-folding--find-next-block))
    (should (eglot-trx-itest--wait
             (lambda () (cl-plusp (length eglot-trx-folding--blocks)))))
    ;; Fold one block.
    (eglot-trx-itest--goto "class Point")
    (hs-toggle-hiding)
    (should (eglot-trx-itest--line-hidden-p "def total"))
    (should-not (eglot-trx-itest--line-hidden-p "class Point"))
    (hs-toggle-hiding)
    (should-not (eglot-trx-itest--line-hidden-p "def total"))
    ;; Fold everything at top level, including the imports.
    (hs-hide-all)
    (should (eglot-trx-itest--line-hidden-p "import sys"))
    (should (eglot-trx-itest--line-hidden-p "def total"))
    (should-not (eglot-trx-itest--line-hidden-p "def show"))
    (hs-show-all)
    ;; New code gets folding ranges once the server has seen it.
    (goto-char (point-max))
    (insert "\n\ndef added() -> int:\n    x = 1\n    return x\n")
    (eglot--signal-textDocument/didChange)
    (let ((start (save-excursion (eglot-trx-itest--goto "def added")
                                 (point))))
      (should (eglot-trx-itest--wait
               (lambda () (eglot-trx-folding--block-at start))))
      (goto-char start)
      (hs-hide-block)
      (should (eglot-trx-itest--line-hidden-p "return x")))
    ;; Hideshow goes back to python-mode's folding when Eglot stops.
    (eglot-shutdown (eglot-current-server))
    (should-not (eq hs-find-next-block-function
                    #'eglot-trx-folding--find-next-block))
    (should hs-minor-mode)))

(ert-deftest eglot-trx-itest-folding-hideshow-first ()
  "Hideshow turned on before Eglot connects is taken over."
  (let ((python-mode-hook (list #'hs-minor-mode)))
    (eglot-trx-itest--with-project _dir
      (should hs-minor-mode)
      (should (eq hs-find-next-block-function
                  #'eglot-trx-folding--find-next-block))
      (should (eglot-trx-itest--wait
               (lambda () (cl-plusp (length eglot-trx-folding--blocks))))))))

(ert-deftest eglot-trx-itest-selection-range ()
  (eglot-trx-itest--with-project _dir
    (eglot-trx-itest--goto "helper(self.x)")
    (forward-char (length "helper(se"))
    (let ((last-command nil) (this-command 'eglot-trx-expand-region))
      (eglot-trx-expand-region)
      (should (equal (buffer-substring (region-beginning) (region-end)) "self"))
      (let ((last-command 'eglot-trx-expand-region))
        (eglot-trx-expand-region)
        (should (equal (buffer-substring (region-beginning) (region-end))
                       "self.x"))
        (eglot-trx-contract-region)
        (should (equal (buffer-substring (region-beginning) (region-end))
                       "self"))))))

(ert-deftest eglot-trx-itest-rename-file ()
  (eglot-trx-itest--with-project dir
    (eglot-trx-rename-file (expand-file-name "pkg/util.py" dir)
                           (expand-file-name "pkg/tools.py" dir))
    (should (file-exists-p (expand-file-name "pkg/tools.py" dir)))
    (should-not (file-exists-p (expand-file-name "pkg/util.py" dir)))
    (should (save-excursion
              (goto-char (point-min))
              (search-forward "from pkg.tools import helper" nil t)))))

(ert-deftest eglot-trx-itest-rename-via-dired ()
  (eglot-trx-itest--with-project dir
    (dired-rename-file (expand-file-name "pkg" dir)
                       (expand-file-name "lib" dir) nil)
    (should (file-directory-p (expand-file-name "lib" dir)))
    (should (save-excursion
              (goto-char (point-min))
              (search-forward "from lib.util import helper" nil t)))))

(ert-deftest eglot-trx-itest-ty-debug-info-workspace-mode ()
  "ty itself reports workspace diagnostic mode."
  (eglot-trx-itest--with-project _dir
    (eglot-trx-ty-debug-info)
    (with-current-buffer "*ty debug info*"
      (should (string-match-p "diagnostic_mode: Workspace" (buffer-string))))))

(ert-deftest eglot-trx-itest-workspace-diagnostics ()
  (eglot-trx-itest--with-project dir
    (let ((flymake-list-only-diagnostics nil)
          (other (expand-file-name "other.py" dir)))
      (eglot-trx-diagnostics--refresh (eglot-current-server))
      (should (eglot-trx-itest--wait
               (lambda () (assoc other flymake-list-only-diagnostics)) 30))
      ;; main.py is open, so Eglot reports it itself.
      (should-not (assoc (expand-file-name "main.py" dir)
                         flymake-list-only-diagnostics))
      (should (string-match-p
               "undefined_name"
               (flymake-diagnostic-text
                (cadr (assoc other flymake-list-only-diagnostics))))))))

(ert-deftest eglot-trx-itest-diagnostic-docs ()
  (eglot-trx-itest--with-project _dir
    (flymake-start)
    (eglot-trx-itest--goto "types.CodeType")
    (should (eglot-trx-itest--wait (lambda () (flymake-diagnostics (point)))
                                   30))
    (let (browsed)
      (cl-letf (((symbol-function 'browse-url) (lambda (u &rest _)
                                                 (setq browsed u))))
        (eglot-trx-browse-diagnostic-docs))
      (should (equal browsed "https://ty.dev/rules#unresolved-reference")))))

(ert-deftest eglot-trx-itest-ty-debug-info ()
  (eglot-trx-itest--with-project _dir
    (eglot-trx-ty-debug-info)
    (with-current-buffer "*ty debug info*"
      (should (string-match-p "Workspace" (buffer-string))))))

(ert-deftest eglot-trx-itest-ty-semantic-tokens ()
  (eglot-trx-itest--with-project _dir
    (should eglot-semantic-tokens-mode)
    (eglot-trx-itest--goto "self.x = x")
    (let ((pos (point)))
      (should (eglot-trx-itest--wait
               (lambda ()
                 (font-lock-ensure)
                 (memq 'eglot-semantic-selfParameter
                       (ensure-list (get-text-property pos 'face))))
               30)))))

;;;; Documentation view

(defvar devdocs-data-dir)

(ert-deftest eglot-trx-itest-docview ()
  "The documentation view shows ty's hover and DevDocs for os.path.join."
  (eglot-trx-itest--with-project dir
    (let ((devdocs-data-dir (expand-file-name "devdocs"
                                              eglot-trx-itest--fixtures))
          (eglot-trx-docview-network nil)
          (eglot-trx-docview-display 'side-window))
      (unwind-protect
          (progn
            (goto-char (point-max))
            (insert "\nos.path.join('a', 'b')\n")
            (search-backward "join")
            (eglot-trx-docview-display)
            (should (eglot-trx-itest--wait
                     (lambda ()
                       (with-current-buffer "*eglot-trx-docs*"
                         (save-excursion
                           (goto-char (point-min))
                           (and (search-forward "Hover\n" nil t)
                                (search-forward "Join one or more path"
                                                nil t)))))
                     30))
            (let ((subject (eglot-trx-docview--view-subject
                            eglot-trx-docview--following)))
              (should (equal (car (plist-get subject :names)) "os.path.join"))
              (should (plist-get subject :hover))
              (should (plist-get subject :definitions))))
        (when-let* ((buffer (get-buffer "*eglot-trx-docs*")))
          (kill-buffer buffer))))))

(provide 'eglot-trx-integration)
;;; eglot-trx-integration.el ends here
