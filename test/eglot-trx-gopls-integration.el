;;; eglot-trx-gopls-integration.el --- Integration tests against gopls  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the gopls extensions, the generic extensions that apply to
;; gopls and the Go backend of the documentation view against a real
;; gopls in --batch, on a copy of test/fixtures/go-project.  gopls is
;; looked up in $EGLOT_TRX_GOPLS, then PATH; tests are skipped when it
;; or the go command is not installed, or when neither `go-ts-mode'
;; (with the Go tree-sitter grammar) nor `go-mode' is available.  The
;; fixture only uses the standard library, and the go command is kept
;; from the network.
;;
;; Run with "make test-integration".

;;; Code:

(require 'ert)
(require 'eglot)
(require 'hideshow)
(require 'eglot-trx)
(require 'eglot-trx-gopls)
(require 'eglot-trx-docview)
(require 'eglot-trx-docview-go)

(defconst eglot-trx-gopls-itest--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the fixture projects.")

;; Eask uses its own `user-emacs-directory', so look for the grammars
;; where Emacs installs them for the user too.
(dolist (dir '("~/.emacs.d/tree-sitter" "~/.config/emacs/tree-sitter"))
  (when (file-directory-p dir)
    (add-to-list 'treesit-extra-load-path (expand-file-name dir) t)))

(defun eglot-trx-gopls-itest--gopls ()
  "Return the gopls to test with, or skip the test."
  (unless (executable-find "go") (ert-skip "go not found"))
  (or (getenv "EGLOT_TRX_GOPLS") (executable-find "gopls")
      (ert-skip "gopls not found")))

(defun eglot-trx-gopls-itest--mode ()
  "Return the Go major mode to test with, or skip the test."
  (cond ((and (require 'go-ts-mode nil t)
              (treesit-language-available-p 'go))
         'go-ts-mode)
        ((require 'go-mode nil t) 'go-mode)
        (t (ert-skip "neither go-ts-mode (with its grammar) nor go-mode"))))

(defun eglot-trx-gopls-itest--wait (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (funcall pred)))

(defconst eglot-trx-gopls-itest--extensions
  '(code-lens diagnostic-docs docview folding gopls/code-lens gopls/commands
              gopls/debug gopls/dialogs gopls/document-links gopls/inlay-hints
              gopls/new-files gopls/semantic-tokens gopls/tests selection-range)
  "The extensions enabled in the tests, sorted.")

(defun eglot-trx-gopls-itest--visit (dir file)
  "Visit FILE of DIR in the Go mode, managed by gopls.  Return its buffer."
  (with-current-buffer (find-file-noselect (expand-file-name file dir))
    (funcall (eglot-trx-gopls-itest--mode))
    (should (eglot-trx-gopls-itest--wait #'eglot-managed-p 30))
    (current-buffer)))

(defmacro eglot-trx-gopls-itest--with-project (dir &rest body)
  "Run BODY with DIR bound to a copy of the fixture, gopls managing it.
BODY runs in the demo.go buffer.  Afterwards shut down servers, kill
buffers in the copy and delete it."
  (declare (indent 1) (debug t))
  `(let* ((gopls (eglot-trx-gopls-itest--gopls))
          (mode (eglot-trx-gopls-itest--mode))
          (,dir (file-name-as-directory
                 (file-truename (make-temp-file "eglot-trx-gopls-itest" t))))
          (process-environment
           (append '("GOTOOLCHAIN=local" "GOPROXY=off" "GOWORK=off"
                     "GOFLAGS=")
                   process-environment))
          (eglot-server-programs `(((go-mode go-ts-mode) . (,gopls))))
          (eglot-autoshutdown nil)
          (eglot-workspace-configuration nil)
          (eglot-trx-extensions nil)
          (was-on eglot-trx-mode))
     (copy-directory (expand-file-name "go-project"
                                       eglot-trx-gopls-itest--fixtures)
                     ,dir nil nil t)
     (apply #'eglot-trx-enable '(go-mode go-ts-mode)
            eglot-trx-gopls-itest--extensions)
     (unwind-protect
         (with-current-buffer (find-file-noselect
                               (expand-file-name "demo.go" ,dir))
           (funcall mode)
           (apply #'eglot (eglot--guess-contact))
           (should (eglot-trx-gopls-itest--wait #'eglot-managed-p 30))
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

(defun eglot-trx-gopls-itest--goto (string)
  "Move point to the start of the first occurrence of STRING."
  (goto-char (point-min))
  (search-forward string)
  (goto-char (match-beginning 0)))

(ert-deftest eglot-trx-gopls-itest-activation ()
  (eglot-trx-gopls-itest--with-project dir
    (let ((server (eglot-current-server)))
      (should (equal (eglot-trx-server-name server) "gopls"))
      (should (equal (sort (copy-sequence eglot-trx--active))
                     eglot-trx-gopls-itest--extensions))
      (should (eq t (plist-get (eglot-initialization-options server)
                               :semanticTokens)))
      (should (equal (thread-first (eglot-client-capabilities server)
                                   (plist-get :experimental)
                                   (plist-get :interactiveResolve)
                                   (plist-get :inputTypes))
                     eglot-trx-gopls--input-types))
      (let ((config (plist-get (eglot--workspace-configuration-plist server dir)
                               :gopls)))
        (should (eq t (thread-first config (plist-get :hints)
                                    (plist-get :parameterNames))))
        (should (eq :json-false (thread-first config (plist-get :hints)
                                              (plist-get :ignoredError))))
        (should (eq t (thread-first config (plist-get :codelenses)
                                    (plist-get :test))))))))

;;;; Semantic tokens and inlay hints

(defun eglot-trx-gopls-itest--faces-at (string &optional offset)
  "Return the faces OFFSET characters into the first STRING, as a list."
  (save-excursion
    (eglot-trx-gopls-itest--goto string)
    (forward-char (or offset 0))
    (ensure-list (get-text-property (point) 'face))))

(ert-deftest eglot-trx-gopls-itest-semantic-tokens ()
  (eglot-trx-gopls-itest--with-project _dir
    (should (eglot-trx-gopls-itest--wait
             (lambda ()
               (font-lock-ensure)
               (memq 'eglot-semantic-label
                     (eglot-trx-gopls-itest--faces-at "outer\n" 1)))
             30))
    ;; `label' may have been set up by clangd's extension first.
    (should (eq (get 'eglot-semantic-format 'face-alias)
                'eglot-trx-gopls-format))
    ;; The format directive of a format string.
    (should (memq 'eglot-semantic-format
                  (eglot-trx-gopls-itest--faces-at "%s greets" 1)))
    (should-not (memq 'eglot-semantic-format
                      (eglot-trx-gopls-itest--faces-at "greets %s" 1)))))

(ert-deftest eglot-trx-gopls-itest-inlay-hints ()
  (eglot-trx-gopls-itest--with-project _dir
    (let ((labels
           (cl-loop for hint across
                    (eglot--request (eglot-current-server) :textDocument/inlayHint
                                    `(:textDocument
                                      ,(eglot--TextDocumentIdentifier)
                                      :range ,(eglot-region-range
                                               (point-min) (point-max))))
                    collect (let ((label (plist-get hint :label)))
                              (if (stringp label) label
                                (mapconcat (lambda (p) (plist-get p :value))
                                           label))))))
      (should (member "limit:" labels))
      (should (member "format:" labels)))))

;;;; Tests and code lenses

(defmacro eglot-trx-gopls-itest--recording-compile (var &rest body)
  "Run BODY with `compilation-start' recording (COMMAND . DIR) in VAR."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'compilation-start)
              (lambda (command &rest _)
                (push (cons command default-directory) ,var)
                nil)))
     ,@body))

(ert-deftest eglot-trx-gopls-itest-tests ()
  (eglot-trx-gopls-itest--with-project dir
    (with-current-buffer (eglot-trx-gopls-itest--visit dir "demo_test.go")
      (let ((runs nil))
        (eglot-trx-gopls-itest--recording-compile runs
          (eglot-trx-gopls-itest--goto "Ann greets")
          (eglot-trx-gopls-test-at-point)
          (eglot-trx-gopls-itest--goto "b.N")
          (eglot-trx-gopls-test-at-point)
          (eglot-trx-gopls-test-package)
          (eglot-trx-gopls-test-rerun))
        (should (equal (reverse runs)
                       (list (cons (eglot-trx-gopls-test-command '("TestGreet"))
                                   dir)
                             (cons (eglot-trx-gopls-test-command
                                    '("BenchmarkGreet"))
                                   dir)
                             (cons "go test ." dir)
                             (cons "go test ." dir))))
        ;; helper is no test: outside of tests, choose one.
        (setq runs nil)
        (eglot-trx-gopls-itest--recording-compile runs
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt choices &rest _)
                       (should (equal (all-completions "" choices)
                                      '("TestGreet" "BenchmarkGreet")))
                       "TestGreet")))
            (eglot-trx-gopls-itest--goto "func helper")
            (eglot-trx-gopls-test-at-point)))
        (should (equal runs (list (cons (eglot-trx-gopls-test-command
                                         '("TestGreet"))
                                        dir))))))))

(ert-deftest eglot-trx-gopls-itest-code-lens ()
  "The \"run test\" lens is on and runs the test with `compile'."
  (eglot-trx-gopls-itest--with-project dir
    (with-current-buffer (eglot-trx-gopls-itest--visit dir "demo_test.go")
      (should (eglot-trx-gopls-itest--wait
               (lambda () eglot-trx-code-lens--lenses) 30))
      (eglot-trx-gopls-itest--goto "func TestGreet")
      (let ((runs nil))
        (eglot-trx-gopls-itest--recording-compile runs
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt choices &rest _)
                       (car (all-completions "run test" choices)))))
            (eglot-trx-code-lens-execute)))
        (should (equal runs (list (cons (eglot-trx-gopls-test-command
                                         '("TestGreet"))
                                        dir))))))))

;;;; Document links and new files

(ert-deftest eglot-trx-gopls-itest-document-links ()
  (eglot-trx-gopls-itest--with-project _dir
    (should (eglot-trx-gopls-itest--wait
             (lambda () eglot-trx-gopls--link-overlays) 30))
    (let ((browsed nil))
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (setq browsed url))))
        (eglot-trx-gopls-itest--goto "\"fmt\"")
        (forward-char 1)
        (eglot-trx-gopls-follow-link)
        (should (equal browsed "https://pkg.go.dev/fmt"))
        (eglot-trx-gopls-itest--goto "go.dev/doc")
        (eglot-trx-gopls-follow-link)
        (should (equal browsed "https://go.dev/doc/effective_go"))))
    (eglot-trx-gopls-itest--goto "Person struct")
    (should-error (eglot-trx-gopls-follow-link) :type 'user-error)))

(ert-deftest eglot-trx-gopls-itest-new-file ()
  "gopls fills a new Go file with the package clause and copyright."
  (eglot-trx-gopls-itest--with-project dir
    (with-current-buffer (eglot-trx-gopls-itest--visit dir "extra.go")
      (should (eglot-trx-gopls-itest--wait
               (lambda () (cl-plusp (buffer-size))) 30))
      (should (equal (buffer-string)
                     "// Copyright 2026 The Demo Authors.\n\npackage demo\n")))
    ;; Files that are not empty are left alone.
    (should (string-prefix-p "// Copyright" (buffer-string)))
    (should (= 1 (how-many "^package " (point-min) (point-max))))))

;;;; Dialogs

(ert-deftest eglot-trx-gopls-itest-dialog-struct-tags ()
  "Adding struct tags asks which tags, and how to name them."
  (eglot-trx-gopls-itest--with-project _dir
    (eglot-trx-gopls-itest--goto "type Person")
    (let* ((beg (point))
           (end (progn (search-forward "}") (point)))
           (action (cl-find "Add struct tags"
                            (eglot--request
                             (eglot-current-server) :textDocument/codeAction
                             `(:textDocument ,(eglot--TextDocumentIdentifier)
                               :range ,(eglot-region-range beg end)
                               :context (:diagnostics [])))
                            :key (lambda (a) (plist-get a :title))
                            :test #'equal))
           (prompts nil))
      (should action)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (prompt &rest _) (push prompt prompts) "json,yaml"))
                ((symbol-function 'completing-read)
                 (lambda (prompt choices &rest _)
                   (push prompt prompts)
                   (should (member "snake_case" (all-completions "" choices)))
                   "snake_case")))
        (eglot-execute (eglot-current-server) (plist-get action :command)))
      (should (= 2 (length prompts)))
      (should (string-prefix-p "Comma-separated list of tags to add"
                               (cadr prompts)))
      (eglot-trx-gopls-itest--goto "Name string")
      (should (looking-at-p "Name string `json:\"name\" yaml:\"name\"`")))))

(ert-deftest eglot-trx-gopls-itest-dialog-implement-interface ()
  "gopls offers to implement an interface, found by workspace symbol."
  (eglot-trx-gopls-itest--with-project _dir
    (eglot-trx-gopls-itest--goto "Person struct")
    (let ((action (cl-find-if
                   (lambda (a) (string-prefix-p "Add methods to Person"
                                                (plist-get a :title)))
                   (eglot--request
                    (eglot-current-server) :textDocument/codeAction
                    `(:textDocument ,(eglot--TextDocumentIdentifier)
                      :range ,(eglot-region-range (point) (point))
                      :context (:diagnostics []))))))
      (should action)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   ;; The server filters the interfaces as typed.
                   (should (member "fmt.Stringer"
                                   (all-completions "Stringer" table)))
                   (should (eq 'eglot-capf
                               (completion-metadata-get
                                (completion-metadata "" table nil)
                                'category)))
                   "fmt.Stringer")))
        (eglot-execute (eglot-current-server) (plist-get action :command)))
      (goto-char (point-min))
      (should (search-forward "func (p *Person) String() string" nil t)))))

;;;; Commands

(ert-deftest eglot-trx-gopls-itest-add-import ()
  (eglot-trx-gopls-itest--with-project _dir
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _)
                 (should (member "os" choices))
                 "os")))
      (call-interactively #'eglot-trx-gopls-add-import))
    (goto-char (point-min))
    (should (search-forward "\"os\"" nil t))))

(ert-deftest eglot-trx-gopls-itest-debug ()
  (eglot-trx-gopls-itest--with-project dir
    (save-window-excursion
      (eglot-trx-gopls-views)
      (with-current-buffer "*gopls views*"
        (should (string-match-p (concat "Root: +" (regexp-quote
                                                   (abbreviate-file-name
                                                    (directory-file-name dir))))
                                (buffer-string))))
      (eglot-trx-gopls-stats)
      (with-current-buffer "*gopls stats*"
        (should (string-match-p "Workspace: [0-9]+ packages, 1 modules"
                                (buffer-string)))))))

;;;; Documentation view

(defun eglot-trx-gopls-itest--subject (string &optional offset)
  "Return the documentation view's subject OFFSET characters into STRING."
  (eglot-trx-gopls-itest--goto string)
  (forward-char (or offset 0))
  (let ((subject 'pending))
    (eglot-trx-docview--resolve-subject (lambda (s) (setq subject s)))
    (should (eglot-trx-gopls-itest--wait
             (lambda () (not (eq subject 'pending))) 30))
    subject))

(defun eglot-trx-gopls-itest--go-doc (subject)
  "Return the text the `go-doc' source shows for SUBJECT, or nil."
  (let ((result 'pending))
    (eglot-trx-docview-go--doc-request
     subject (lambda (status payload) (setq result (cons status payload))))
    (should (eglot-trx-gopls-itest--wait
             (lambda () (not (eq result 'pending))) 30))
    (should (eq (car result) 'ok))
    (and (cdr result)
         (substring-no-properties
          (eglot-trx-docview-go-render-doc (plist-get (cdr result) :text))))))

(ert-deftest eglot-trx-gopls-itest-docview ()
  (eglot-trx-gopls-itest--with-project dir
    ;; A method of the standard library.
    (let ((subject (eglot-trx-gopls-itest--subject "WriteString")))
      (should (equal (plist-get subject :go-package) "strings"))
      (should (equal (plist-get subject :go-symbol) "Builder.WriteString"))
      (should (string-match-p "\\`go1\\." (plist-get subject :go-version)))
      (should (equal (eglot-trx-docview-go-pkgsite-page subject)
                     (concat "https://pkg.go.dev/strings@"
                             (plist-get subject :go-version))))
      (should (member "strings.Builder.WriteString" (plist-get subject :names)))
      (should (string-search "func (b *Builder) WriteString(s string)"
                             (eglot-trx-gopls-itest--go-doc subject))))
    ;; An unexported function of the main module: no pkg.go.dev page.
    (let ((subject (eglot-trx-gopls-itest--subject "count(10)")))
      (should (equal (plist-get subject :go-package) "example.com/demo"))
      (should (equal (plist-get subject :go-symbol) "count"))
      (should (equal (plist-get subject :go-dir) dir))
      (should-not (plist-get subject :go-version))
      (should-not (eglot-trx-docview-go-pkgsite-page subject))
      (should (string-search "count counts up to limit"
                             (eglot-trx-gopls-itest--go-doc subject))))
    ;; A method of the main module.
    (let ((subject (eglot-trx-gopls-itest--subject "Greet(name")))
      (should (equal (plist-get subject :go-symbol) "Person.Greet"))
      (should (string-search "Greet returns the greeting"
                             (eglot-trx-gopls-itest--go-doc subject))))
    ;; A package, through its name in a selector.
    (let ((subject (eglot-trx-gopls-itest--subject "fmt.Sprintf")))
      (should (equal (plist-get subject :go-package) "fmt"))
      (should-not (plist-get subject :go-symbol))
      (should (string-search "Package fmt implements formatted I/O"
                             (eglot-trx-gopls-itest--go-doc subject))))))

;;;; Generic extensions

(ert-deftest eglot-trx-gopls-itest-folding ()
  (eglot-trx-gopls-itest--with-project _dir
    (hs-minor-mode 1)
    (eglot-trx-gopls-itest--goto "func count")
    (should (eglot-trx-gopls-itest--wait
             (lambda ()
               (ignore-errors (hs-hide-block))
               (hs-already-hidden-p))
             30))
    (should (looking-at-p "func count(limit int) int {"))))

(ert-deftest eglot-trx-gopls-itest-selection-range ()
  (eglot-trx-gopls-itest--with-project _dir
    (eglot-trx-gopls-itest--goto "p.Name, name")
    (forward-char 3)
    (let ((last-command nil) (this-command 'eglot-trx-expand-region))
      (eglot-trx-expand-region)
      (should (equal (buffer-substring (region-beginning) (region-end)) "Name"))
      (let ((last-command 'eglot-trx-expand-region))
        (eglot-trx-expand-region)
        (should (equal (buffer-substring (region-beginning) (region-end))
                       "p.Name"))))))

(ert-deftest eglot-trx-gopls-itest-diagnostic-docs ()
  "gopls's analyzers link their diagnostics to their documentation."
  (eglot-trx-gopls-itest--with-project _dir
    (eglot-trx-gopls-itest--goto "return count(10)")
    (insert "fmt.Printf(\"%d\\n\", \"x\")\n\t")
    (eglot-trx-gopls-itest--goto "fmt.Printf")
    (let ((browsed nil))
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (setq browsed url))))
        (should (eglot-trx-gopls-itest--wait
                 (lambda ()
                   (eglot--signal-textDocument/didChange)
                   ;; Flymake starts on an idle timer, never idle in
                   ;; --batch.
                   (flymake-start)
                   (ignore-errors (eglot-trx-browse-diagnostic-docs))
                   browsed)
                 30)))
      (should (string-match-p "\\`https://pkg\\.go\\.dev/.*/printf" browsed)))))

(provide 'eglot-trx-gopls-integration)
;;; eglot-trx-gopls-integration.el ends here
