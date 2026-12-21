;;; eglot-trx-clangd-integration.el --- Integration tests against clangd  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the clangd extensions, and the generic extensions that apply
;; to clangd, against a real clangd in --batch, on a copy of
;; test/fixtures/c-project.  clangd is looked up in $EGLOT_TRX_CLANGD,
;; then PATH; tests are skipped when it is not installed.  The fixture
;; includes <vector>, so a C++ standard library must be installed too.
;;
;; Run with "make test-integration".

;;; Code:

(require 'ert)
(require 'eglot)
(require 'cc-mode)
(require 'eglot-trx)
(require 'eglot-trx-clangd)
(require 'eglot-trx-docview)

(defconst eglot-trx-clangd-itest--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the fixture projects.")

(defun eglot-trx-clangd-itest--clangd ()
  "Return the clangd to test with, or skip the test."
  (or (getenv "EGLOT_TRX_CLANGD") (executable-find "clangd")
      (ert-skip "clangd not found")))

(defun eglot-trx-clangd-itest--wait (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (funcall pred)))

(defconst eglot-trx-clangd-itest--extensions
  '(clangd/commands clangd/debug clangd/file-status clangd/inactive-regions
                    clangd/semantic-tokens diagnostic-docs folding
                    selection-range)
  "The extensions enabled in the tests, sorted.")

(defun eglot-trx-clangd-itest--visit (dir file)
  "Visit FILE of DIR in `c++-mode', managed by clangd.  Return its buffer."
  (with-current-buffer (find-file-noselect (expand-file-name file dir))
    (c++-mode)
    (should (eglot-trx-clangd-itest--wait #'eglot-managed-p 30))
    (current-buffer)))

(defmacro eglot-trx-clangd-itest--with-project (dir &rest body)
  "Run BODY with DIR bound to a copy of the fixture, clangd managing it.
BODY runs in the src/main.cpp buffer.  Afterwards shut down servers,
kill buffers in the copy and delete it."
  (declare (indent 1) (debug t))
  `(let* ((clangd (eglot-trx-clangd-itest--clangd))
          (,dir (file-name-as-directory
                 (file-truename (make-temp-file "eglot-trx-clangd-itest" t))))
          (project-vc-extra-root-markers '("compile_flags.txt"))
          (eglot-server-programs
           ;; No background index: it is not needed, and would write
           ;; into the copy while it is deleted.
           `(((c-mode c++-mode) . (,clangd "--background-index=false"))))
          (eglot-autoshutdown nil)
          (eglot-workspace-configuration nil)
          (eglot-trx-extensions nil)
          (was-on eglot-trx-mode))
     (copy-directory (expand-file-name "c-project"
                                       eglot-trx-clangd-itest--fixtures)
                     ,dir nil nil t)
     (apply #'eglot-trx-enable '(c-mode c++-mode)
            eglot-trx-clangd-itest--extensions)
     (unwind-protect
         (with-current-buffer (find-file-noselect
                               (expand-file-name "src/main.cpp" ,dir))
           (c++-mode)
           (apply #'eglot (eglot--guess-contact))
           (should (eglot-trx-clangd-itest--wait #'eglot-managed-p 30))
           ,@body)
       (dolist (b (buffer-list))
         (when-let* ((f (buffer-file-name b)))
           (when (string-prefix-p ,dir (file-truename f))
             (with-current-buffer b
               (when-let* ((s (eglot-current-server))
                           ((jsonrpc-running-p s)))
                 (with-timeout (10)
                   (ignore-errors (eglot-shutdown s nil 5))))
               (set-buffer-modified-p nil))
             (kill-buffer b))))
       (eglot-trx-mode (if was-on 1 -1))
       (delete-directory ,dir t))))

(defun eglot-trx-clangd-itest--goto (string)
  "Move point to the start of the first occurrence of STRING."
  (goto-char (point-min))
  (search-forward string)
  (goto-char (match-beginning 0)))

(ert-deftest eglot-trx-clangd-itest-activation ()
  (eglot-trx-clangd-itest--with-project _dir
    (let ((server (eglot-current-server)))
      (should (equal (eglot-trx-server-name server) "clangd"))
      (should (equal (sort (copy-sequence eglot-trx--active))
                     eglot-trx-clangd-itest--extensions))
      (should (eq t (plist-get (eglot-initialization-options server)
                               :clangdFileStatus)))
      (should (equal (thread-first (eglot-client-capabilities server)
                                   (plist-get :textDocument)
                                   (plist-get :inactiveRegionsCapabilities))
                     '(:inactiveRegions t))))))

;;;; Inactive regions and file status

(ert-deftest eglot-trx-clangd-itest-inactive-regions ()
  (eglot-trx-clangd-itest--with-project _dir
    (eglot-trx-clangd-itest--goto "never_compiled")
    (should (eglot-trx-clangd-itest--wait
             (lambda ()
               (cl-some (lambda (ov) (overlay-get ov 'eglot-trx-clangd-inactive))
                        (overlays-at (point))))
             30))
    ;; Only the skipped line.
    (should (= 1 (length eglot-trx-clangd--inactive-overlays)))
    (eglot-trx-clangd-itest--goto "int n = 0")
    (should-not (cl-some (lambda (ov) (overlay-get ov 'eglot-trx-clangd-inactive))
                         (overlays-at (point))))
    ;; Defining the macro activates the code.
    (goto-char (point-min))
    (search-forward "#if 0")
    (replace-match "#if 1")
    (eglot--signal-textDocument/didChange)
    (should (eglot-trx-clangd-itest--wait
             (lambda () (null eglot-trx-clangd--inactive-overlays))
             30))))

(ert-deftest eglot-trx-clangd-itest-file-status ()
  (eglot-trx-clangd-itest--with-project _dir
    (should (memq 'eglot-trx-clangd-mode-line eglot-mode-line-format))
    (should (eglot-trx-clangd-itest--wait
             (lambda () (equal eglot-trx-clangd--file-status "idle"))
             30))
    ;; `format-mode-line' gives "" in --batch, so call what it would.
    (should (equal (eglot-trx-clangd--mode-line) ""))
    ;; While clangd works on the file, it shows.  The busy states can
    ;; be over before the test looks, so record them all.
    (let* ((buffer (current-buffer))
           (shown nil)
           (watch (lambda (_sym new op where)
                    (when (and (eq op 'set) (eq where buffer))
                      (push (eglot-trx-clangd--status-string new) shown)))))
      (add-variable-watcher 'eglot-trx-clangd--file-status watch)
      (unwind-protect
          (progn
            (goto-char (point-max))
            (insert "\n// Edited.\n")
            (eglot--signal-textDocument/didChange)
            (should (eglot-trx-clangd-itest--wait
                     (lambda () (member "" shown))
                     30)))
        (remove-variable-watcher 'eglot-trx-clangd--file-status watch))
      (should (cl-some (lambda (s) (string-prefix-p "clangd:" s)) shown)))))

;;;; Semantic tokens

(defun eglot-trx-clangd-itest--faces-at (string)
  "Return the faces at the first occurrence of STRING, as a list."
  (save-excursion
    (eglot-trx-clangd-itest--goto string)
    (ensure-list (get-text-property (point) 'face))))

(ert-deftest eglot-trx-clangd-itest-semantic-tokens ()
  (eglot-trx-clangd-itest--with-project _dir
    (should (eglot-trx-clangd-itest--wait
             (lambda ()
               (font-lock-ensure)
               (memq 'eglot-semantic-concept
                     (eglot-trx-clangd-itest--faces-at "Small")))
             30))
    (should (eq (get 'eglot-semantic-concept 'face-alias)
                'eglot-trx-clangd-concept))
    ;; `values' may be modified by grow().
    (should (memq 'eglot-semantic-usedAsMutableReference
                  (eglot-trx-clangd-itest--faces-at "values);")))
    (should (memq 'eglot-semantic-label
                  (eglot-trx-clangd-itest--faces-at "done;")))))

;;;; Commands

(ert-deftest eglot-trx-clangd-itest-switch-source-header ()
  (eglot-trx-clangd-itest--with-project dir
    (with-current-buffer (eglot-trx-clangd-itest--visit dir "src/shapes.cpp")
      (save-window-excursion
        (eglot-trx-clangd-switch-source-header)
        (should (equal buffer-file-name
                       (expand-file-name "src/shapes.hpp" dir)))
        (c++-mode)
        (should (eglot-trx-clangd-itest--wait #'eglot-managed-p 30))
        (eglot-trx-clangd-switch-source-header)
        (should (equal buffer-file-name
                       (expand-file-name "src/shapes.cpp" dir)))))))

(ert-deftest eglot-trx-clangd-itest-symbol-info ()
  (eglot-trx-clangd-itest--with-project _dir
    (eglot-trx-clangd-itest--goto "push_back")
    (should (equal (mapcar #'eglot-trx-clangd-qualified-name
                           (eglot-trx-clangd--symbol-info))
                   '("std::vector::push_back")))
    (eglot-trx-clangd-itest--goto "total_area(square)")
    (let ((kill-ring nil)
          (inhibit-message t))
      (eglot-trx-clangd-symbol-info t)
      (should (equal (car kill-ring) "geo::total_area")))))

(ert-deftest eglot-trx-clangd-itest-docview-names ()
  "The documentation view looks C++ symbols up by their qualified names."
  (eglot-trx-clangd-itest--with-project _dir
    (eglot-trx-clangd-itest--goto "push_back")
    (let ((subject 'pending))
      (eglot-trx-docview--resolve-subject (lambda (s) (setq subject s)))
      (should (eglot-trx-clangd-itest--wait
               (lambda () (not (eq subject 'pending)))
               30))
      (should (equal (plist-get subject :names)
                     '("std::vector::push_back" "push_back"))))))

;;;; Debugging views

(ert-deftest eglot-trx-clangd-itest-ast ()
  (eglot-trx-clangd-itest--with-project _dir
    (let ((source (current-buffer)))
      (save-window-excursion
        (eglot-trx-clangd-itest--goto "push_back")
        (eglot-trx-clangd-view-ast)
        (with-current-buffer "*clangd AST*"
          (should (equal (buffer-substring-no-properties
                          (point-min) (line-end-position))
                         "Member push_back (expression)"))
          (forward-line 1)
          (should (looking-at-p "  DeclRef values (expression)"))
          ;; The node's button selects its source.
          (push-button (+ 2 (point)))
          (should (eq (current-buffer) source))
          (should (looking-at-p "values\\.push_back"))))
      ;; Nothing at an #include.
      (goto-char (point-min))
      (should-error (eglot-trx-clangd-view-ast) :type 'user-error))))

(ert-deftest eglot-trx-clangd-itest-memory-usage ()
  (eglot-trx-clangd-itest--with-project _dir
    (save-window-excursion
      (let ((eglot-trx-clangd-memory-threshold 0))
        (eglot-trx-clangd-memory-usage))
      (with-current-buffer "*clangd memory usage*"
        (goto-char (point-min))
        (should (looking-at-p " *[0-9.]+[kMG]?  clangd$"))
        (forward-line 1)
        (should (looking-at-p " *[0-9.]+[kMG]?    clangd_server$"))))
    ;; With the default threshold, small entries are grouped.
    (save-window-excursion
      (eglot-trx-clangd-memory-usage)
      (with-current-buffer "*clangd memory usage*"
        (should (re-search-forward "[0-9]+ smaller entr" nil t))))))

;;;; Generic extensions

(ert-deftest eglot-trx-clangd-itest-diagnostic-docs ()
  "clang-tidy diagnostics link to the check's documentation."
  (eglot-trx-clangd-itest--with-project _dir
    (eglot-trx-clangd-itest--goto "n = 0")
    (let ((browsed nil))
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (setq browsed url))))
        (should (eglot-trx-clangd-itest--wait
                 (lambda ()
                   ;; Flymake starts on an idle timer, never idle in
                   ;; --batch.
                   (flymake-start)
                   (ignore-errors (eglot-trx-browse-diagnostic-docs))
                   browsed)
                 30)))
      (should (equal browsed "https://clang.llvm.org/extra/clang-tidy/\
checks/readability/identifier-length.html")))))

(ert-deftest eglot-trx-clangd-itest-folding ()
  (eglot-trx-clangd-itest--with-project _dir
    (hs-minor-mode 1)
    (eglot-trx-clangd-itest--goto "int main")
    (should (eglot-trx-clangd-itest--wait
             (lambda ()
               (ignore-errors (hs-hide-block))
               (hs-already-hidden-p))
             30))
    ;; clangd gives character positions: `int main() {...}'.
    (should (looking-at-p "int main() {"))))

(provide 'eglot-trx-clangd-integration)
;;; eglot-trx-clangd-integration.el ends here
