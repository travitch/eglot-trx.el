;;; eglot-trx-rust-analyzer-integration.el --- Integration tests against rust-analyzer  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the rust-analyzer extensions against a real rust-analyzer in
;; --batch, on a copy of test/fixtures/rust-project.  Tests are
;; skipped when rust-analyzer or cargo is not installed.
;; rust-analyzer is looked up in $EGLOT_TRX_RUST_ANALYZER, then PATH.
;;
;; Run with "make test-integration".

;;; Code:

(require 'ert)
(require 'eglot)
(require 'eglot-trx)
(require 'eglot-trx-rust-analyzer)

(defconst eglot-trx-ra-itest--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the fixture projects.")

(define-derived-mode eglot-trx-ra-itest-mode prog-mode "Rust"
  "Stand-in for a Rust major mode, when rust-ts-mode is unusable.")

(defun eglot-trx-ra-itest--mode ()
  "Return the major mode to edit Rust with in the tests."
  (if (and (require 'rust-ts-mode nil t) (treesit-ready-p 'rust t))
      'rust-ts-mode
    'eglot-trx-ra-itest-mode))

(defun eglot-trx-ra-itest--wait (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun eglot-trx-ra-itest--quiescent-p ()
  "Non-nil when the current server reports it has finished working."
  (when-let* ((status (gethash (eglot-current-server)
                               eglot-trx-rust-analyzer--status)))
    (eq t (plist-get status :quiescent))))

(defvar eglot-trx-ra-itest--refreshes 0
  "Number of diagnostic refreshes handled.")

(defmacro eglot-trx-ra-itest--with-project (dir &rest body)
  "Run BODY with DIR bound to a copy of the fixture.
BODY runs in the src/lib.rs buffer, managed by rust-analyzer, once it
has finished indexing.  Afterwards shut down servers, kill buffers in
the copy and delete it."
  (declare (indent 1) (debug t))
  `(let* ((ra (or (getenv "EGLOT_TRX_RUST_ANALYZER")
                  (executable-find "rust-analyzer")
                  (ert-skip "rust-analyzer not found")))
          (_ (or (executable-find "cargo") (ert-skip "cargo not found")))
          (mode (eglot-trx-ra-itest--mode))
          (,dir (file-name-as-directory
                 (file-truename (make-temp-file "eglot-trx-ra-itest" t))))
          (eglot-server-programs `((,mode ,ra)))
          (eglot-autoshutdown nil)
          (eglot-trx-extensions nil)
          (eglot-trx-ra-itest--refreshes 0)
          (was-on eglot-trx-mode))
     (copy-directory (expand-file-name "rust-project"
                                       eglot-trx-ra-itest--fixtures)
                     ,dir nil nil t)
     (eglot-trx-enable mode
                       'diagnostic-refresh 'code-lens 'rust-analyzer/code-lens
                       'rust-analyzer/semantic-tokens 'rust-analyzer/commands
                       'rust-analyzer/debug 'rust-analyzer/runnables
                       'rust-analyzer/server-status)
     (advice-add 'eglot-trx-diagnostics--pull :before
                 (lambda (&rest _) (cl-incf eglot-trx-ra-itest--refreshes))
                 '((name . eglot-trx-ra-itest)))
     (unwind-protect
         (with-current-buffer (find-file-noselect
                               (expand-file-name "src/lib.rs" ,dir))
           (funcall mode)
           (apply #'eglot (eglot--guess-contact))
           (should (eglot-trx-ra-itest--wait #'eglot-managed-p 30))
           (should (eglot-trx-ra-itest--wait #'eglot-trx-ra-itest--quiescent-p
                                             120))
           ,@body)
       (advice-remove 'eglot-trx-diagnostics--pull 'eglot-trx-ra-itest)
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

(defun eglot-trx-ra-itest--goto (string)
  "Move point to the start of the first occurrence of STRING."
  (goto-char (point-min))
  (search-forward string)
  (goto-char (match-beginning 0)))

(defun eglot-trx-ra-itest--buffer-string (name)
  "Return the contents of buffer NAME."
  (with-current-buffer name (buffer-string)))

(ert-deftest eglot-trx-ra-itest-activation ()
  (eglot-trx-ra-itest--with-project _dir
    (should (equal (sort (copy-sequence eglot-trx--active))
                   '(code-lens diagnostic-refresh
                     rust-analyzer/code-lens
                     rust-analyzer/commands rust-analyzer/debug
                     rust-analyzer/runnables rust-analyzer/semantic-tokens
                     rust-analyzer/server-status)))
    (should (equal (plist-get (eglot-client-capabilities (eglot-current-server))
                              :experimental)
                   '(:commands (:commands ["rust-analyzer.runSingle"
                                           "rust-analyzer.showReferences"
                                           "rust-analyzer.gotoLocation"])
                     :localDocs t :serverStatusNotification t)))
    (should (memq 'eglot-trx-rust-analyzer-mode-line eglot-mode-line-format))))

(ert-deftest eglot-trx-ra-itest-diagnostic-refresh ()
  "rust-analyzer asks for a refresh after indexing, and we pull."
  (eglot-trx-ra-itest--with-project _dir
    (should (eglot-trx-ra-itest--wait
             (lambda () (cl-plusp eglot-trx-ra-itest--refreshes)) 10))))

(ert-deftest eglot-trx-ra-itest-semantic-tokens ()
  (eglot-trx-ra-itest--with-project _dir
    (should eglot-semantic-tokens-mode)
    (cl-flet ((has-face (string face)
                (eglot-trx-ra-itest--goto string)
                (let ((pos (point)))
                  (eglot-trx-ra-itest--wait
                   (lambda ()
                     (font-lock-ensure)
                     (memq face (ensure-list (get-text-property pos 'face))))
                   30))))
      (should (has-face "'a str" 'eglot-semantic-lifetime))
      (should (has-face "counts:" 'eglot-semantic-mutable))
      (should (has-face "usize {" 'eglot-semantic-builtinType)))))

(ert-deftest eglot-trx-ra-itest-expand-macro ()
  (eglot-trx-ra-itest--with-project _dir
    (eglot-trx-ra-itest--goto "square!(3)")
    (eglot-trx-rust-analyzer-expand-macro)
    (should (string-match-p "Recursive expansion of square!\\(.\\|\n\\)*3 \\* 3"
                            (eglot-trx-ra-itest--buffer-string
                             "*rust-analyzer macro expansion*")))))

(ert-deftest eglot-trx-ra-itest-open-docs ()
  (eglot-trx-ra-itest--with-project _dir
    (eglot-trx-ra-itest--goto "HashMap::new")
    (let (browsed)
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (u &rest _) (setq browsed u))))
        (eglot-trx-rust-analyzer-open-docs t))
      (should (equal browsed "https://doc.rust-lang.org/stable/std/collections/hash/map/struct.HashMap.html")))))

(ert-deftest eglot-trx-ra-itest-navigation ()
  (eglot-trx-ra-itest--with-project dir
    (let ((lib (current-buffer)))
      (save-window-excursion
        (eglot-trx-rust-analyzer-open-cargo-toml)
        (should (equal (buffer-file-name)
                       (expand-file-name "Cargo.toml" dir))))
      ;; The crate root has two children, util and tests, to choose
      ;; from.  rust-analyzer gives their declarations.
      (save-window-excursion
        (goto-char (point-min))
        (eglot-trx-rust-analyzer-child-modules)
        (let ((xrefs (eglot-trx-ra-itest--buffer-string "*xref*")))
          (should (string-match-p "mod util;" xrefs))
          (should (string-match-p "mod tests" xrefs))))
      (save-window-excursion
        (find-file (expand-file-name "src/util.rs" dir))
        ;; Not necessarily the mode `auto-mode-alist' picks (under
        ;; Eask, the tree-sitter grammar may not be found).
        (funcall (eglot-trx-ra-itest--mode))
        (should (eglot-trx-ra-itest--wait #'eglot-managed-p 30))
        (eglot-trx-rust-analyzer-parent-module)
        (should (eq (current-buffer) lib))
        (should (looking-at-p "util"))))))

(ert-deftest eglot-trx-ra-itest-debug-views ()
  (eglot-trx-ra-itest--with-project _dir
    (eglot-trx-rust-analyzer-view-syntax-tree)
    (with-current-buffer "*rust-analyzer syntax tree*"
      (goto-char (point-min))
      (should (looking-at-p "SOURCE_FILE@1:0"))
      (should (re-search-forward "IDENT@.*\"count\"" nil t))
      (should (button-at (match-beginning 0))))
    (eglot-trx-ra-itest--goto "counts.len()")
    (eglot-trx-rust-analyzer-view-mir)
    (should (string-match-p "fn count"
                            (eglot-trx-ra-itest--buffer-string
                             "*rust-analyzer MIR*")))
    (eglot-trx-rust-analyzer-view-crate-graph)
    (should (string-match-p "digraph"
                            (eglot-trx-ra-itest--buffer-string
                             "*rust-analyzer crate graph*")))
    (eglot-trx-rust-analyzer-status)
    (should (string-match-p "Workspaces"
                            (eglot-trx-ra-itest--buffer-string
                             "*rust-analyzer status*")))))

(ert-deftest eglot-trx-ra-itest-run-test ()
  "Run the test at point with cargo, as rust-analyzer says to."
  (eglot-trx-ra-itest--with-project _dir
    (eglot-trx-ra-itest--goto "assert_eq!")
    (let ((buf (cl-letf (((symbol-function 'completing-read)
                          (lambda (_prompt coll &rest _)
                            (should (assoc "test tests::counts_one" coll))
                            "test tests::counts_one")))
                 (eglot-trx-rust-analyzer-run))))
      (should (eglot-trx-ra-itest--wait
               (lambda () (not (get-buffer-process buf))) 300))
      (with-current-buffer buf
        (should (string-match-p "test tests::counts_one \\.\\.\\. ok"
                                (buffer-string)))
        (should (string-match-p "Compilation finished" (buffer-string)))))))

;;;; Code lenses

(defun eglot-trx-ra-itest--lens-titles (string)
  "Return the code lens titles shown on the line containing STRING."
  (eglot-trx-ra-itest--goto string)
  (mapcar (lambda (l) (plist-get (plist-get l :command) :title))
          (eglot-trx-code-lens--on-line)))

(ert-deftest eglot-trx-ra-itest-code-lens ()
  (eglot-trx-ra-itest--with-project _dir
    ;; The implementations lens arrives unresolved, then is resolved.
    (should (eglot-trx-ra-itest--wait
             (lambda ()
               (equal (eglot-trx-ra-itest--lens-titles "pub struct Counter")
                      '("1 implementation")))
             30))
    (should (equal (eglot-trx-ra-itest--lens-titles "fn counts_one")
                   '("▶︎ Run Test")))
    (should (equal (eglot-trx-ra-itest--lens-titles "mod tests")
                   '("▶︎ Run Tests")))
    ;; rust-analyzer.showReferences: one implementation, so go there.
    (save-window-excursion
      (eglot-trx-ra-itest--goto "pub struct Counter")
      (eglot-trx-code-lens-execute)
      (should (looking-at-p "impl Default for Counter")))
    ;; rust-analyzer.runSingle: run the test.
    (eglot-trx-ra-itest--goto "fn counts_one")
    (let ((buf (eglot-trx-code-lens-execute)))
      (should (eglot-trx-ra-itest--wait
               (lambda () (not (get-buffer-process buf))) 300))
      (with-current-buffer buf
        (should (string-match-p "test tests::counts_one \\.\\.\\. ok"
                                (buffer-string)))))
    ;; Lenses follow edits.
    (goto-char (point-min))
    (insert "// A new first line.\n")
    (eglot--signal-textDocument/didChange)
    (should (eglot-trx-ra-itest--wait
             (lambda ()
               (equal (eglot-trx-ra-itest--lens-titles "pub struct Counter")
                      '("1 implementation")))
             30))))

;;;; Documentation view

(defvar devdocs-data-dir)

(defun eglot-trx-ra-itest--docview-text ()
  "Return the text of the following documentation view, or \"\"."
  (if-let* ((buffer (get-buffer "*eglot-trx-docs*")))
      (with-current-buffer buffer
        (buffer-substring-no-properties (point-min) (point-max)))
    ""))

(ert-deftest eglot-trx-ra-itest-docview ()
  "The documentation view shows hover, rustdoc and DevDocs sections."
  (eglot-trx-ra-itest--with-project dir
    (let ((devdocs-data-dir (expand-file-name "devdocs"
                                              eglot-trx-ra-itest--fixtures))
          (eglot-trx-docview-network nil)
          (eglot-trx-docview-display 'side-window)
          ;; The mode may be a stand-in for rust-ts-mode.
          (eglot-trx-docview-sources-alist
           `((,major-mode lsp-hover docs-rs devdocs)))
          (eglot-trx-docview-devdocs-alist
           `((,major-mode "\\`rust\\'"))))
      (unwind-protect
          (progn
            (search-forward "HashMap::new")
            (backward-char 1)
            (eglot-trx-docview-display)
            (should (eglot-trx-ra-itest--wait
                     (lambda ()
                       (string-search "std::collections::hash_map::HashMap::new"
                                      (eglot-trx-ra-itest--docview-text)))
                     30))
            (let ((text (eglot-trx-ra-itest--docview-text))
                  (subject (eglot-trx-docview--view-subject
                            eglot-trx-docview--following)))
              ;; rust-analyzer's hover.
              (should (string-prefix-p "Hover\n" text))
              (should (string-search "Creates an empty" text))
              ;; The subject, from externalDocs.
              (should (equal (plist-get subject :crate) "std"))
              (should (member "HashMap::new" (plist-get subject :names)))
              ;; DevDocs, from the fixture documents.
              (should (string-search "\nDevDocs\n" text))
              ;; The rustdoc page, offline only if rustup installed it.
              (when-let* ((local (plist-get (plist-get subject :external-docs)
                                            :local)))
                (when (file-exists-p (eglot-uri-to-path
                                      (eglot-trx-docview--strip-fragment
                                       local)))
                  (should (eglot-trx-ra-itest--wait
                           (lambda ()
                             (string-search "\nRust documentation\nlocal"
                                            (eglot-trx-ra-itest--docview-text)))
                           10)))))
            ;; Following point, to an item of the crate.
            (goto-char (point-min))
            (search-forward "fn longest")
            (backward-char 2)
            (run-hooks 'post-command-hook)
            (should (eglot-trx-ra-itest--wait
                     (lambda ()
                       (string-search "longest"
                                      (eglot-trx-ra-itest--docview-text)))
                     30)))
        (when-let* ((buffer (get-buffer "*eglot-trx-docs*")))
          (kill-buffer buffer))))))

(provide 'eglot-trx-rust-analyzer-integration)
;;; eglot-trx-rust-analyzer-integration.el ends here
