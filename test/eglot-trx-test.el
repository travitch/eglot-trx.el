;;; eglot-trx-test.el --- Unit tests for eglot-trx  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests that need no language server.  Server objects are stood in for
;; by symbols, with the few Eglot accessors used mocked out.

;;; Code:

(require 'ert)
(require 'eglot-trx)
(require 'eglot-trx-ty)
(require 'eglot-trx-rust-analyzer)
(require 'eglot-trx-zuban)
(require 'eglot-trx-jdtls)
(require 'eglot-trx-typescript)
(require 'eglot-trx-clangd)
(require 'python)  ; For the derived-mode relationships of python-ts-mode.
(require 'typescript-ts-mode)  ; And of tsx-ts-mode.
(require 'cc-mode)

(defmacro eglot-trx-test--with-config (config &rest body)
  "Run BODY with `eglot-trx-extensions' bound to CONFIG.
`eglot-trx-mode' is restored afterwards."
  (declare (indent 1) (debug t))
  `(let ((eglot-trx-extensions ,config)
         (was eglot-trx-mode))
     (unwind-protect (progn ,@body)
       (unless (eq was eglot-trx-mode)
         (eglot-trx-mode (if was 1 -1))))))

(defmacro eglot-trx-test--with-server (spec &rest body)
  "Run BODY with fake server accessors.
SPEC is (NAME CAPABILITIES MODES): the server name, its capability
plist and its major modes."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'eglot--capabilities)
              (lambda (_) ,(nth 1 spec)))
             ((symbol-function 'eglot--server-info)
              (lambda (_) (list :name ,(nth 0 spec))))
             ((symbol-function 'eglot--major-modes)
              (lambda (_) ,(nth 2 spec))))
     ,@body))

;;;; Registry and configuration

(ert-deftest eglot-trx-test-feature-for ()
  (should (eq (eglot-trx--feature-for 'folding) 'eglot-trx))
  (should (eq (eglot-trx--feature-for 'ty/debug-info) 'eglot-trx-ty))
  (should (eq (eglot-trx--feature-for 'rust-analyzer/x)
              'eglot-trx-rust-analyzer)))

(ert-deftest eglot-trx-test-unknown-extension ()
  (should-error (eglot-trx--extension 'no-such-extension) :type 'user-error)
  (should-error (eglot-trx--extension 'nolang/nothing) :type 'user-error)
  (should-not (eglot-trx--extension 'no-such-extension t)))

(ert-deftest eglot-trx-test-builtin-extensions-registered ()
  (dolist (name '(folding selection-range will-rename workspace-diagnostics
                          diagnostic-docs diagnostic-refresh code-lens
                          ty/semantic-tokens ty/debug-info
                          ty/workspace-diagnostics
                          zuban/workspace-diagnostics zuban/status
                          rust-analyzer/semantic-tokens rust-analyzer/commands
                          rust-analyzer/debug rust-analyzer/runnables
                          rust-analyzer/server-status rust-analyzer/code-lens))
    (should (eglot-trx-extension-p (eglot-trx--extension name)))))

(ert-deftest eglot-trx-test-mode-matching ()
  (should (eglot-trx--mode-matches-p t 'anything-mode))
  (should (eglot-trx--mode-matches-p 'python-mode 'python-mode))
  (should (eglot-trx--mode-matches-p '(c-mode python-base-mode)
                                     'python-ts-mode))
  (should-not (eglot-trx--mode-matches-p 'python-mode 'c-mode)))

(ert-deftest eglot-trx-test-extensions-for-modes ()
  (eglot-trx-test--with-config '((python-base-mode folding ty/debug-info)
                                 (t selection-range folding)
                                 (c-mode will-rename))
    (should (equal (eglot-trx--extensions-for-modes '(python-ts-mode))
                   '(folding ty/debug-info selection-range)))
    (should (equal (eglot-trx--extensions-for-modes '(c-mode))
                   '(selection-range folding will-rename)))))

(ert-deftest eglot-trx-test-enable-merges ()
  (eglot-trx-test--with-config nil
    (eglot-trx-enable 'python-mode 'folding)
    (eglot-trx-enable 'python-mode 'folding 'selection-range)
    (eglot-trx-enable '(c-mode c++-mode) 'folding)
    (should eglot-trx-mode)
    (should (equal eglot-trx-extensions
                   '((python-mode folding selection-range)
                     ((c-mode c++-mode) folding))))
    (should-error (eglot-trx-enable 'python-mode 'flding) :type 'user-error)))

;;;; Server checks

(ert-deftest eglot-trx-test-server-capable ()
  (eglot-trx-test--with-server
      ("srv" '(:foldingRangeProvider t
               :hoverProvider :json-false
               :diagnosticProvider (:identifier "x" :workspaceDiagnostics t)
               :workspace (:fileOperations (:willRename (:filters [1]))))
             '(python-mode))
    (should (eq t (eglot-trx-server-capable 'srv :foldingRangeProvider)))
    (should-not (eglot-trx-server-capable 'srv :hoverProvider))
    (should-not (eglot-trx-server-capable 'srv :renameProvider))
    (should (eq t (eglot-trx-server-capable
                   'srv :diagnosticProvider :workspaceDiagnostics)))
    (should (equal [1] (eglot-trx-server-capable
                        'srv :workspace :fileOperations :willRename :filters)))
    (should-not (eglot-trx-server-capable
                 'srv :foldingRangeProvider :nested))
    (let ((eglot-ignored-server-capabilities '(:foldingRangeProvider)))
      (should-not (eglot-trx-server-capable 'srv :foldingRangeProvider)))))

(ert-deftest eglot-trx-test-usable-p ()
  (eglot-trx-test--with-server ("ty" '(:foldingRangeProvider t) '(python-mode))
    (should (eq t (eglot-trx--usable-p (eglot-trx--extension 'folding) 'srv)))
    (should (stringp (eglot-trx--usable-p
                      (eglot-trx--extension 'selection-range) 'srv))))
  (eglot-trx-test--with-server ("pyright" '(:executeCommandProvider t)
                                '(python-mode))
    (should (string-match-p "needs server ty"
                            (eglot-trx--usable-p
                             (eglot-trx--extension 'ty/debug-info) 'srv)))))

(ert-deftest eglot-trx-test-enabled-for-server ()
  (eglot-trx-test--with-config '((python-base-mode will-rename))
    (eglot-trx-mode 1)
    (eglot-trx-test--with-server ("ty" '(:workspace (:fileOperations t))
                                  '(python-ts-mode))
      (should (eglot-trx-enabled-for-server-p 'will-rename 'srv))
      (should-not (eglot-trx-enabled-for-server-p 'folding 'srv)))
    (eglot-trx-test--with-server ("ty" '(:workspace (:fileOperations t))
                                  '(c-mode))
      (should-not (eglot-trx-enabled-for-server-p 'will-rename 'srv)))))

;;;; Recognizing servers without serverInfo

(defvar eglot-trx-test--command nil
  "Command line of the fake server in the :server-p tests.")

(eglot-trx-define-extension eglot-trx-test-by-command
  "Test extension recognizing its server by its command."
  :server-p (lambda (server) (eglot-trx-server-command-p server "tsls")))

(eglot-trx-define-extension eglot-trx-test-by-either
  "Test extension recognizing its server by name or command."
  :servers '("named")
  :server-p (lambda (server) (eglot-trx-server-command-p server "tsls")))

(eglot-trx-define-extension eglot-trx-test-by-broken
  "Test extension whose :server-p fails."
  :server-p (lambda (_) (error "Boom")))

(defmacro eglot-trx-test--with-command (&rest body)
  "Run BODY with `srv' running `eglot-trx-test--command'."
  (declare (indent 0) (debug t))
  `(cl-letf (((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
             ((symbol-function 'process-command)
              (lambda (_) eglot-trx-test--command))
             ((symbol-function 'jsonrpc-name) (lambda (_) "srv")))
     ,@body))

(ert-deftest eglot-trx-test-server-p ()
  (let ((warning-minimum-log-level :emergency)
        (by-command (eglot-trx--extension 'eglot-trx-test-by-command))
        (by-either (eglot-trx--extension 'eglot-trx-test-by-either)))
    (eglot-trx-test--with-command
      ;; No serverInfo: recognized by the command line.
      (eglot-trx-test--with-server (nil nil '(fundamental-mode))
        (let ((eglot-trx-test--command '("/usr/bin/tsls" "--stdio")))
          (should (eq t (eglot-trx--usable-p by-command 'srv)))
          (should (eq t (eglot-trx--usable-p by-either 'srv))))
        (let ((eglot-trx-test--command '("other")))
          (should (string-match-p
                   "not recognized by :server-p), have unnamed server"
                   (eglot-trx--usable-p by-command 'srv)))
          (should (string-match-p
                   "needs server named (or one recognized by :server-p), \
have unnamed server"
                   (eglot-trx--usable-p by-either 'srv)))
          ;; A failing predicate does not match.
          (should (stringp (eglot-trx--usable-p
                            (eglot-trx--extension 'eglot-trx-test-by-broken)
                            'srv)))))
      ;; Either :servers or :server-p suffices.
      (eglot-trx-test--with-server ("named" nil '(fundamental-mode))
        (let ((eglot-trx-test--command '("other")))
          (should (eq t (eglot-trx--usable-p by-either 'srv)))
          (should (stringp (eglot-trx--usable-p by-command 'srv))))))))

(ert-deftest eglot-trx-test-server-p-activation ()
  (eglot-trx-test--with-config '((fundamental-mode eglot-trx-test-by-command))
    (eglot-trx-test--with-command
      (eglot-trx-test--with-server (nil nil '(fundamental-mode))
        (with-temp-buffer
          (cl-letf* ((buf (current-buffer))
                     ((symbol-function 'eglot-current-server) (lambda () 'srv))
                     ((symbol-function 'eglot-managed-p)
                      (lambda () (eq (current-buffer) buf))))
            (let ((eglot-trx-test--command '("tsls" "--stdio")))
              (eglot-trx-mode 1)
              (should (eglot-trx-active-p 'eglot-trx-test-by-command))
              (should (eglot-trx-enabled-for-server-p
                       'eglot-trx-test-by-command 'srv)))
            (let ((eglot-trx-test--command '("other")))
              (eglot-trx--refresh-all)
              (should-not (eglot-trx-active-p 'eglot-trx-test-by-command))
              (eglot-trx-status)
              (with-current-buffer "*eglot-trx status*"
                (should (string-match-p
                         "eglot-trx-test-by-command +server not supported"
                         (buffer-string)))))))))))

;;;; Initialization options

(ert-deftest eglot-trx-test-merge-init-options ()
  (should (equal (eglot-trx--merge-init-options (make-hash-table) '(:a 1))
                 '(:a 1)))
  (should (equal (eglot-trx--merge-init-options '(:a 0 :b 2) '(:a 1 :c 3))
                 '(:a 0 :b 2 :c 3)))
  (should (equal (eglot-trx--merge-init-options '(:a 0) nil) '(:a 0)))
  (should (equal (eglot-trx--merge-init-options nil '(:a 1)) '(:a 1)))
  (let ((h (make-hash-table)))
    (puthash "x" 1 h)
    (should (eq (eglot-trx--merge-init-options h '(:a 1)) h))))

(ert-deftest eglot-trx-test-merge-init-options-nested ()
  ;; Nested objects from different sources combine.
  (should (equal (eglot-trx--merge-init-options
                  '(:ext (:a t) :settings (:java (:x 1)))
                  '(:ext (:b t) :settings (:java (:y 2)) :bundles []))
                 '(:ext (:a t :b t) :settings (:java (:x 1 :y 2))
                   :bundles [])))
  ;; BASE wins on conflicting leaves, including explicit nil/false.
  (should (equal (eglot-trx--merge-init-options
                  '(:ext (:a :json-false :b nil)) '(:ext (:a t :b t :c t)))
                 '(:ext (:a :json-false :b nil :c t))))
  ;; A non-object in BASE is not replaced by an object, or vice versa.
  (should (equal (eglot-trx--merge-init-options '(:a 1) '(:a (:b 2)))
                 '(:a 1)))
  (should (equal (eglot-trx--merge-init-options '(:a (:b 2)) '(:a 1))
                 '(:a (:b 2))))
  ;; Nested empty JSON objects are filled in.
  (should (equal (eglot-trx--merge-init-options
                  `(:a ,(make-hash-table)) '(:a (:b 2)))
                 '(:a (:b 2))))
  ;; Arguments are not modified.
  (let ((base (list :ext (list :a t))))
    (eglot-trx--merge-init-options base '(:ext (:b t)))
    (should (equal base '(:ext (:a t))))))

(ert-deftest eglot-trx-test-server-command-p ()
  (cl-letf (((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
            ((symbol-function 'process-command)
             (lambda (_) '("/usr/bin/uvx" "ty" "server"))))
    (should (eglot-trx-server-command-p 'srv "ty"))
    (should (eglot-trx-server-command-p 'srv "uvx"))
    (should-not (eglot-trx-server-command-p 'srv "pyright"))
    ;; Arguments must follow the program.
    (should (eglot-trx-server-command-p 'srv "ty" "server"))
    (should (eglot-trx-server-command-p 'srv "uvx" "server"))
    (should-not (eglot-trx-server-command-p 'srv "ty" "uvx"))
    (should-not (eglot-trx-server-command-p 'srv "ty" "server" "--lsp"))))

(ert-deftest eglot-trx-test-init-options-method ()
  (eglot-trx-test--with-config '((python-base-mode ty/workspace-diagnostics))
    (eglot-trx-mode 1)
    (cl-letf (((symbol-function 'eglot--major-modes)
               (lambda (_) '(python-ts-mode)))
              ((symbol-function 'eglot--saved-initargs) (lambda (_) nil))
              ((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
              ((symbol-function 'process-command)
               (lambda (_) '("ty" "server"))))
      (should (equal (eglot-initialization-options 'srv)
                     '(:diagnosticMode "workspace")))
      ;; The user's own setting wins.
      (cl-letf (((symbol-function 'eglot--saved-initargs)
                 (lambda (_) '(:initializationOptions
                               (:diagnosticMode "openFilesOnly")))))
        (should (equal (eglot-initialization-options 'srv)
                       '(:diagnosticMode "openFilesOnly"))))
      ;; Other servers are left alone.
      (cl-letf (((symbol-function 'process-command)
                 (lambda (_) '("pyright-langserver" "--stdio"))))
        (should (hash-table-p (eglot-initialization-options 'srv)))))))

;;;; Activation

(defvar eglot-trx-test--log nil)

(eglot-trx-define-extension eglot-trx-test-ext
  "Test extension."
  :capability '(:hoverProvider)
  :setup (lambda () (push 'setup eglot-trx-test--log))
  :teardown (lambda () (push 'teardown eglot-trx-test--log))
  :enable (lambda () (push 'enable eglot-trx-test--log))
  :disable (lambda () (push 'disable eglot-trx-test--log)))

(eglot-trx-define-extension eglot-trx-test-broken
  "Extension whose enable function fails."
  :enable (lambda () (error "Boom")))

(ert-deftest eglot-trx-test-activation ()
  (let ((eglot-trx-test--log nil)
        (warning-minimum-log-level :emergency))
    (eglot-trx-test--with-config '((fundamental-mode eglot-trx-test-ext
                                                     eglot-trx-test-broken))
      (eglot-trx-test--with-server ("srv" '(:hoverProvider t) nil)
        (with-temp-buffer
          (cl-letf* ((buf (current-buffer))
                     ((symbol-function 'eglot-current-server) (lambda () 'srv))
                     ((symbol-function 'eglot-managed-p)
                      (lambda () (eq (current-buffer) buf))))
            ;; Turning the mode on sets up, then activates in managed
            ;; buffers.  The broken extension is skipped with a warning.
            (eglot-trx-mode 1)
            (should (equal eglot-trx--active '(eglot-trx-test-ext)))
            (should (equal eglot-trx-test--log '(enable setup)))
            ;; Re-running the hook does not enable twice.
            (eglot-trx--managed-mode-hook)
            (should (equal eglot-trx-test--log '(enable setup)))
            (cl-letf (((symbol-function 'eglot-managed-p) (lambda () nil)))
              (eglot-trx--managed-mode-hook))
            (should-not eglot-trx--active)
            (should (equal eglot-trx-test--log '(disable enable setup)))
            (eglot-trx-mode -1)
            (should (eq 'teardown (car eglot-trx-test--log)))))))))

(ert-deftest eglot-trx-test-require-active ()
  (with-temp-buffer
    (should-error (eglot-trx-require-active 'folding) :type 'user-error)
    (setq eglot-trx--active '(folding))
    (should-not (eglot-trx-require-active 'folding))))

;;;; Folding

(defconst eglot-trx-test--fold-text "\
import os
import sys

# one
# two
class A:
    def f(self):
        return 1

    def g(self):
        return 2
"
  "Python text for the folding tests.")

(defconst eglot-trx-test--fold-ranges
  [(:startLine 0 :endLine 1 :kind "imports")
   (:startLine 3 :endLine 4 :kind "comment")
   (:startLine 5 :endLine 10)
   (:startLine 6 :endLine 7)
   (:startLine 9 :endLine 10)]
  "LSP folding ranges of `eglot-trx-test--fold-text'.")

(defmacro eglot-trx-test--with-folding (text ranges &rest body)
  "Run BODY in a `python-mode' buffer with TEXT and hideshow on.
The folding extension is installed with the LSP folding RANGES, as if
the server had answered."
  (declare (indent 2) (debug t))
  `(with-temp-buffer
     (insert ,text)
     (python-mode)
     (hs-minor-mode 1)
     (setq eglot-trx--active '(folding))
     (eglot-trx-folding--install)
     (eglot-trx-folding--apply ,ranges)
     (goto-char (point-min))
     ,@body))

(defun eglot-trx-test--line (n)
  "Return the position of the first non-blank on line N (0-based)."
  (save-excursion
    (goto-char (point-min))
    (forward-line n)
    (skip-chars-forward " \t")
    (point)))

(defun eglot-trx-test--hidden-p (n)
  "Non-nil if line N (0-based) is hidden."
  (invisible-p (eglot-trx-test--line n)))

(ert-deftest eglot-trx-test-fold-blocks ()
  (eglot-trx-test--with-folding eglot-trx-test--fold-text
      eglot-trx-test--fold-ranges
    (let ((class (eglot-trx-folding--block-at (eglot-trx-test--line 5)))
          (f (eglot-trx-folding--block-at (eglot-trx-test--line 6))))
      (should (= (nth 1 class) (save-excursion
                                 (goto-char (eglot-trx-test--line 5))
                                 (line-end-position))))
      (should (= (nth 2 class) (save-excursion
                                 (goto-char (eglot-trx-test--line 10))
                                 (line-end-position))))
      ;; START is the first non-blank of the line.
      (should (equal (buffer-substring (car f) (+ 3 (car f))) "def"))
      ;; Comments are not code blocks.
      (should-not (eglot-trx-folding--block-at (eglot-trx-test--line 3)))
      ;; Innermost block around a position.
      (should (eq (eglot-trx-folding--block-around (eglot-trx-test--line 7))
                  f))
      (should (eq (eglot-trx-folding--block-around (eglot-trx-test--line 8))
                  class))
      (should-not (eglot-trx-folding--block-around (eglot-trx-test--line 2))))))

(ert-deftest eglot-trx-test-fold-hide-block ()
  (eglot-trx-test--with-folding eglot-trx-test--fold-text
      eglot-trx-test--fold-ranges
    (goto-char (eglot-trx-test--line 5))
    (hs-hide-block)
    (should (eglot-trx-test--hidden-p 6))
    (should (eglot-trx-test--hidden-p 10))
    (should-not (eglot-trx-test--hidden-p 5))
    (should (hs-already-hidden-p))
    (hs-show-block)
    (should-not (eglot-trx-test--hidden-p 6))
    ;; Inside a method body, the method is the block.
    (goto-char (eglot-trx-test--line 7))
    (hs-toggle-hiding)
    (should (eglot-trx-test--hidden-p 7))
    (should-not (eglot-trx-test--hidden-p 9))))

(ert-deftest eglot-trx-test-fold-hide-all ()
  (eglot-trx-test--with-folding eglot-trx-test--fold-text
      eglot-trx-test--fold-ranges
    (let ((hs-hide-comments-when-hiding-all t))
      (hs-hide-all)
      (dolist (n '(1 4 6 10)) (should (eglot-trx-test--hidden-p n)))
      (dolist (n '(0 3 5)) (should-not (eglot-trx-test--hidden-p n))))
    (hs-show-all)
    (let ((hs-hide-comments-when-hiding-all nil))
      (hs-hide-all)
      (should (eglot-trx-test--hidden-p 1))
      (should-not (eglot-trx-test--hidden-p 4)))))

(ert-deftest eglot-trx-test-fold-hide-level ()
  (eglot-trx-test--with-folding eglot-trx-test--fold-text
      eglot-trx-test--fold-ranges
    (goto-char (eglot-trx-test--line 5))
    (hs-hide-level 1)
    (dolist (n '(7 10)) (should (eglot-trx-test--hidden-p n)))
    (dolist (n '(5 6 9)) (should-not (eglot-trx-test--hidden-p n)))))

(ert-deftest eglot-trx-test-fold-follows-edits ()
  (eglot-trx-test--with-folding eglot-trx-test--fold-text
      eglot-trx-test--fold-ranges
    (insert "x = 1\n\n")
    (goto-char (eglot-trx-test--line 7))
    (should (looking-at-p "class A"))
    (hs-hide-block)
    (should (eglot-trx-test--hidden-p 8))))

(ert-deftest eglot-trx-test-fold-characters ()
  ;; A brace language: the server says where inside the lines to fold.
  (eglot-trx-test--with-folding "void f() {\n  x;\n}\n"
      [(:startLine 0 :startCharacter 10 :endLine 2 :endCharacter 0)]
    (hs-hide-block)
    (should (invisible-p 11))
    (should-not (invisible-p 10))
    (should-not (invisible-p (save-excursion (goto-char (point-min))
                                             (search-forward "}")
                                             (1- (point)))))))

(ert-deftest eglot-trx-test-fold-uninstall ()
  (with-temp-buffer
    (python-mode)
    (hs-minor-mode 1)
    (let ((before hs-find-next-block-function)
          (before-local (local-variable-p 'hs-forward-sexp-function)))
      (eglot-trx-folding--install)
      (should (eq hs-find-next-block-function
                  #'eglot-trx-folding--find-next-block))
      (eglot-trx-folding--reset)
      (should (eq hs-find-next-block-function before))
      (should (eq (local-variable-p 'hs-forward-sexp-function)
                  before-local)))))

;;;; Selection ranges

(ert-deftest eglot-trx-test-selection-next ()
  (let ((chain '((5 . 5) (5 . 8) (3 . 8) (1 . 20))))
    (should (equal (eglot-trx-selection--next chain 5 5) '(5 . 8)))
    (should (equal (eglot-trx-selection--next chain 5 8) '(3 . 8)))
    (should (equal (eglot-trx-selection--next chain 4 6) '(3 . 8)))
    (should-not (eglot-trx-selection--next chain 1 20))))

;;;; Rename filters

(ert-deftest eglot-trx-test-rename-filters ()
  (let* ((dir (make-temp-file "eglot-trx-test" t))
         (py (expand-file-name "mod.py" dir))
         (txt (expand-file-name "notes.txt" dir))
         (sub (expand-file-name "pkg" dir))
         ;; As advertised by ty 1.5.
         (filters [(:pattern (:glob "**/*.{py,pyi}" :matches "file")
                    :scheme "file")
                   (:pattern (:glob "**/*" :matches "folder") :scheme "file")]))
    (unwind-protect
        (progn
          (write-region "" nil py) (write-region "" nil txt)
          (make-directory sub)
          (should (eglot-trx-rename--filters-match-p filters py))
          (should-not (eglot-trx-rename--filters-match-p filters txt))
          (should (eglot-trx-rename--filters-match-p filters sub))
          (should (eglot-trx-rename--filters-match-p
                   [(:pattern (:glob "**/*.PY" :options (:ignoreCase t)))]
                   py))
          (should-not (eglot-trx-rename--filters-match-p
                       [(:scheme "untitled" :pattern (:glob "**/*"))] py)))
      (delete-directory dir t))))

(defmacro eglot-trx-test--with-rename-server (requests notes &rest body)
  "Run BODY with a fake server for every file, recording its messages.
REQUESTS and NOTES are variables, to which the params of
willRenameFiles requests and didRenameFiles notifications are pushed."
  (declare (indent 2) (debug t))
  `(cl-letf (((symbol-function 'eglot-trx-rename--servers)
              (lambda (_file _op) '(srv)))
             ((symbol-function 'jsonrpc-name) (lambda (_) "srv"))
             ((symbol-function 'jsonrpc-request)
              (lambda (_server method params &rest _)
                (should (eq method :workspace/willRenameFiles))
                (push params ,requests)
                nil))
             ((symbol-function 'jsonrpc-notify)
              (lambda (_server method params)
                (should (eq method :workspace/didRenameFiles))
                (push params ,notes))))
     (unwind-protect
         (progn
           (eglot-trx-rename--setup)
           ,@body)
       (eglot-trx-rename--teardown))))

(defun eglot-trx-test--renamed (params)
  "Return the (OLD . NEW) base names in RenameFilesParams PARAMS."
  (mapcar (lambda (f)
            (cons (file-name-nondirectory (eglot-uri-to-path (plist-get f :oldUri)))
                  (file-name-nondirectory (eglot-uri-to-path (plist-get f :newUri)))))
          (plist-get params :files)))

(ert-deftest eglot-trx-test-rename-dired-batch ()
  "A Dired rename of several files asks each server once."
  (let* ((dir (file-name-as-directory (make-temp-file "eglot-trx-rename" t)))
         (target (file-name-as-directory (expand-file-name "sub" dir)))
         (files (mapcar (lambda (n) (expand-file-name n dir))
                        '("a.py" "b.py" "c.py")))
         (eglot-trx-rename-advise-dired t)
         requests notes)
    (unwind-protect
        (progn
          (make-directory target)
          (dolist (f files) (write-region "" nil f))
          (eglot-trx-test--with-rename-server requests notes
            (with-current-buffer (dired-noselect dir)
              (unwind-protect
                  (dired-create-files
                   #'dired-rename-file "Move" files
                   (lambda (from)
                     (expand-file-name (file-name-nondirectory from) target)))
                (kill-buffer))))
          (should (= 1 (length requests)))
          (should (equal (eglot-trx-test--renamed (car requests))
                         '(("a.py" . "a.py") ("b.py" . "b.py")
                           ("c.py" . "c.py"))))
          (should (string-suffix-p "/sub/a.py"
                                   (plist-get (aref (plist-get (car requests)
                                                               :files)
                                                    0)
                                              :newUri)))
          (should (= 1 (length notes)))
          (should (= 3 (length (plist-get (car notes) :files))))
          (should (file-exists-p (expand-file-name "c.py" target))))
      (delete-directory dir t))))

(ert-deftest eglot-trx-test-rename-dired-asking ()
  "A rename whose names are asked for is reported file by file."
  (let* ((dir (file-name-as-directory (make-temp-file "eglot-trx-rename" t)))
         (files (mapcar (lambda (n) (expand-file-name n dir)) '("a.py" "b.py")))
         (eglot-trx-rename-advise-dired t)
         (asked 0)
         requests notes)
    (unwind-protect
        (progn
          (dolist (f files) (write-region "" nil f))
          (eglot-trx-test--with-rename-server requests notes
            (with-current-buffer (dired-noselect dir)
              (unwind-protect
                  (cl-letf (((symbol-function 'dired-query)
                             (lambda (&rest _) (cl-incf asked) t)))
                    (dired-create-files
                     #'dired-rename-file "Rename" files
                     (lambda (from)
                       (and (dired-query 'q "Rename %s?" from)
                            (concat from ".bak")))))
                (kill-buffer))))
          (should (= asked 2))           ; Not asked twice.
          (should (= 2 (length requests)))
          (should (= 1 (length notes)))
          (should (file-exists-p (expand-file-name "b.py.bak" dir))))
      (delete-directory dir t))))

(ert-deftest eglot-trx-test-rename-wdired-batch ()
  "Wdired renames ask each server once, cycles included."
  (require 'wdired)
  (let* ((dir (file-name-as-directory (make-temp-file "eglot-trx-rename" t)))
         (a (expand-file-name "a.py" dir))
         (b (expand-file-name "b.py" dir))
         (c (expand-file-name "c.py" dir))
         (eglot-trx-rename-advise-dired t)
         (wdired-use-interactive-rename nil)
         requests notes)
    (unwind-protect
        (progn
          (write-region "a" nil a) (write-region "b" nil b)
          (eglot-trx-test--with-rename-server requests notes
            (with-current-buffer (dired-noselect dir)
              (unwind-protect
                  (wdired-do-renames (list (cons a b) (cons b a)
                                           (cons c (expand-file-name "d.py" dir))))
                (kill-buffer))))
          (should (= 1 (length requests)))
          (should (equal (eglot-trx-test--renamed (car requests))
                         '(("a.py" . "b.py") ("b.py" . "a.py")
                           ("c.py" . "d.py"))))
          ;; c.py does not exist: its rename failed.
          (should (= 1 (length notes)))
          (should (equal (sort (eglot-trx-test--renamed (car notes)))
                         '(("a.py" . "b.py") ("b.py" . "a.py")))))
      (delete-directory dir t))))

(ert-deftest eglot-trx-test-rename-timeout ()
  "A server that sends no edits in time does not prevent the rename."
  (let* ((dir (file-name-as-directory (make-temp-file "eglot-trx-rename" t)))
         (a (expand-file-name "a.py" dir))
         (eglot-trx-rename-timeout 0.1)
         timeout messages)
    (unwind-protect
        (progn
          (write-region "" nil a)
          (cl-letf (((symbol-function 'eglot-trx-rename--servers)
                     (lambda (_file _op) '(srv)))
                    ((symbol-function 'jsonrpc-name) (lambda (_) "srv"))
                    ((symbol-function 'jsonrpc-request)
                     (lambda (_server _method _params &rest args)
                       (setq timeout (plist-get args :timeout))
                       (signal 'jsonrpc-error
                               '("request id=1 failed:"
                                 (jsonrpc-error-message . "Timed out")))))
                    ((symbol-function 'jsonrpc-notify) #'ignore)
                    ((symbol-function 'message)
                     (lambda (&rest args) (push (apply #'format args) messages))))
            (eglot-trx-rename-file a (expand-file-name "b.py" dir)))
          (should (eql timeout 0.1))
          (should (file-exists-p (expand-file-name "b.py" dir)))
          (should (cl-some (lambda (m) (string-search "within 0.1s" m))
                           messages)))
      (delete-directory dir t))))

;;;; Workspace diagnostics

(ert-deftest eglot-trx-test-diagnostics-store ()
  (let* ((flymake-list-only-diagnostics
          (list (cons (propertize "/p/stale.py" 'eglot--server 'srv) '(stale))
                (cons (propertize "/p/kept.py" 'eglot--server 'srv) '(kept))
                (cons (propertize "/p/x.py" 'eglot--server 'other) '(other))))
         (diag '(:range (:start (:line 1 :character 2)
                         :end (:line 1 :character 5))
                 :severity 2 :code "c" :source "s" :message "m"))
         (reports `[(:kind "full" :uri "file:///p/a.py" :items [,diag])
                    (:kind "full" :uri "file:///p/clean.py" :items [])
                    (:kind "full" :uri "file:///p/open.py" :items [,diag])
                    (:kind "unchanged" :uri "file:///p/kept.py")]))
    (cl-letf (((symbol-function 'eglot--managed-buffers) #'ignore)
              ((symbol-function 'eglot-trx-diagnostics--visited-paths)
               (lambda (_)
                 (let ((h (make-hash-table :test #'equal)))
                   (puthash "/p/open.py" t h)
                   h)))
              (eglot-trx-diagnostics--reports
               (make-hash-table :test #'eq)))
      (should (= 2 (eglot-trx-diagnostics--store 'srv reports))))
    (should (equal (sort (mapcar (lambda (e) (substring-no-properties (car e)))
                                 flymake-list-only-diagnostics))
                   '("/p/a.py" "/p/kept.py" "/p/x.py")))
    (let ((d (car (alist-get "/p/a.py" flymake-list-only-diagnostics
                             nil nil #'equal))))
      (should (eq (flymake-diagnostic-type d) 'eglot-warning))
      (should (equal (flymake-diagnostic-beg d) '(2 . 3)))
      (should (eq (alist-get 'eglot-lsp-diag (flymake-diagnostic-data d))
                  diag)))))

(ert-deftest eglot-trx-test-diagnostics-result-ids ()
  "Result ids are sent back, and unchanged reports keep diagnostics."
  (let* ((flymake-list-only-diagnostics nil)
         (eglot-trx-diagnostics--reports (make-hash-table :test #'eq))
         (diag '(:range (:start (:line 0 :character 0)
                         :end (:line 0 :character 1))
                 :severity 1 :message "m"))
         sent)
    (cl-letf (((symbol-function 'eglot--managed-buffers) #'ignore)
              ((symbol-function 'eglot-trx-server-capable) #'ignore)
              ((symbol-function 'jsonrpc-async-request)
               (lambda (_server _method params &rest args)
                 (push (plist-get params :previousResultIds) sent)
                 (funcall (plist-get args :success-fn)
                          (list :items
                                (if (cdr sent)
                                    ;; The second time, a.py is unchanged
                                    ;; and b.py is gone.
                                    [(:kind "unchanged" :uri "file:///p/a.py"
                                      :resultId "a2")]
                                  `[(:kind "full" :uri "file:///p/a.py"
                                     :resultId "a1" :items [,diag])
                                    (:kind "full" :uri "file:///p/b.py"
                                     :resultId "b1" :items [,diag])
                                    (:kind "full" :uri "file:///p/c.py"
                                     :items [])]))))))
      (eglot-trx-diagnostics--refresh 'srv)
      (should (equal (car sent) []))
      (should (= 2 (length flymake-list-only-diagnostics)))
      (eglot-trx-diagnostics--refresh 'srv)
      (should (equal (sort (append (car sent) nil)
                           :key (lambda (e) (plist-get e :uri)))
                     '((:uri "file:///p/a.py" :value "a1")
                       (:uri "file:///p/b.py" :value "b1"))))
      (should (equal (mapcar #'car flymake-list-only-diagnostics)
                     '("/p/a.py")))
      (should (= 1 (length (cdar flymake-list-only-diagnostics))))
      ;; Eglot dropping its entry (when the file is visited, say) does
      ;; not lose the diagnostics an unchanged report keeps.
      (setq flymake-list-only-diagnostics nil)
      (eglot-trx-diagnostics--refresh 'srv)
      (should (equal (car sent) [(:uri "file:///p/a.py" :value "a2")]))
      (should (= 1 (length (cdar flymake-list-only-diagnostics)))))))

(ert-deftest eglot-trx-test-diagnostic-refresh ()
  (eglot-trx-test--with-config '((python-base-mode diagnostic-refresh))
    (eglot-trx-mode 1)
    (eglot-trx-test--with-server ("ty" '(:diagnosticProvider (:identifier "x"))
                                  '(python-mode))
      (let ((eglot-trx-diagnostics--refresh-timers nil)
            pulled)
        ;; Refreshes are coalesced into one delayed pull.
        (should-not (eglot-handle-request 'srv 'workspace/diagnostic/refresh))
        (eglot-handle-request 'srv 'workspace/diagnostic/refresh)
        (should (= 1 (length eglot-trx-diagnostics--refresh-timers)))
        (cancel-timer (cdar eglot-trx-diagnostics--refresh-timers))
        (with-temp-buffer
          (let ((buf (current-buffer)))
            (setq-local eglot--flymake-report-fn #'ignore)
            (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_) t))
                      ((symbol-function 'eglot--managed-buffers)
                       (lambda (_) (list buf)))
                      ((symbol-function 'eglot--flymake-pull)
                       (lambda () (push (current-buffer) pulled))))
              (eglot-trx-diagnostics--pull 'srv))))
        (should (= 1 (length pulled)))
        (should-not eglot-trx-diagnostics--refresh-timers)))))

;;;; Client capabilities

(defmacro eglot-trx-test--with-fake-server (var &rest body)
  "Run BODY with VAR bound to an unconnected Eglot server object.
It is enough for `eglot-client-capabilities'."
  (declare (indent 1) (debug t))
  `(let ((proc (make-pipe-process :name "eglot-trx-test" :noquery t)))
     (unwind-protect
         (let ((,var (make-instance 'eglot-lsp-server :process proc)))
           (oset ,var project '(transient . "/tmp/"))
           ,@body)
       (delete-process proc))))

(ert-deftest eglot-trx-test-merge-capabilities ()
  (should (equal (eglot-trx--merge-capabilities
                  '(:a (:b 1 :c 2) :d t) '(:a (:c 3 :e 4) :f (:g t)))
                 '(:a (:b 1 :c 3 :e 4) :d t :f (:g t))))
  (should (equal (eglot-trx--merge-capabilities
                  `(:experimental ,(make-hash-table)) '(:experimental (:x t)))
                 '(:experimental (:x t))))
  (should (equal (eglot-trx--merge-capabilities '(:a :json-false) '(:a t))
                 '(:a t)))
  (should (equal (eglot-trx--merge-capabilities '(:a 1) nil) '(:a 1))))

(ert-deftest eglot-trx-test-client-capabilities-method ()
  (eglot-trx-test--with-config
      '((python-base-mode diagnostic-docs diagnostic-refresh))
    (eglot-trx-mode 1)
    (cl-letf (((symbol-function 'eglot--major-modes)
               (lambda (_) '(python-ts-mode))))
      (eglot-trx-test--with-fake-server srv
        (let ((caps (eglot-client-capabilities srv)))
          (should (eq t (thread-first caps
                                      (plist-get :textDocument)
                                      (plist-get :publishDiagnostics)
                                      (plist-get :codeDescriptionSupport))))
          ;; Eglot's own capabilities are kept.
          (should (thread-first caps
                                (plist-get :textDocument)
                                (plist-get :publishDiagnostics)
                                (plist-get :tagSupport)))
          (should (eq t (thread-first caps
                                      (plist-get :workspace)
                                      (plist-get :diagnostics)
                                      (plist-get :refreshSupport))))
          (should (eq t (thread-first caps
                                      (plist-get :workspace)
                                      (plist-get :applyEdit)))))))))

;;;; Client-side commands

(ert-deftest eglot-trx-test-client-commands ()
  (let ((eglot-trx--client-commands nil)
        called sent)
    (cl-letf (((symbol-function 'eglot--request)
               (lambda (_server method params &rest _)
                 (push (cons method params) sent))))
      (eglot-trx-add-client-command
       "my.cmd" (lambda (server args) (setq called (list server args))))
      (eglot-execute 'srv '(:title "T" :command "my.cmd" :arguments [1 2]))
      (should (equal called '(srv (1 2))))
      ;; Other commands still go to the server.
      (eglot-execute 'srv '(:title "T" :command "other" :arguments []))
      (should (equal (caar sent) :workspace/executeCommand))
      (eglot-trx-remove-client-command "my.cmd")
      (should-not eglot-trx--client-commands))))

;;;; Workspace configuration

(ert-deftest eglot-trx-test-configuration-lookup ()
  (should (equal (eglot-trx--configuration-lookup
                  '(:a (:b (:c 1))) '("a" "b" "c"))
                 1))
  (should (equal (eglot-trx--configuration-lookup
                  '(:a.b (:c 2)) '("a" "b" "c"))
                 2))
  (should (equal (eglot-trx--configuration-lookup
                  '(:a (:b (:c 1))) '("a" "b"))
                 '(:c 1)))
  (should-not (eglot-trx--configuration-lookup '(:a (:b 1)) '("a" "b" "c")))
  (should-not (eglot-trx--configuration-lookup nil '("a")))
  (should-not (eglot-trx--configuration-lookup (make-hash-table) '("a"))))

(ert-deftest eglot-trx-test-configuration-handlers ()
  (let ((eglot-trx--configuration-handlers nil)
        (warning-minimum-log-level :emergency)
        (enabled '(a b c))
        calls)
    (eglot-trx-add-configuration-handler
     'a (lambda (server section path)
          (push (list server section path) calls)
          (and (equal section "x.y") 1)))
    (eglot-trx-add-configuration-handler
     'b (lambda (_ section _) (and (member section '("x.y" "x.z")) 2)))
    (eglot-trx-add-configuration-handler 'c (lambda (&rest _) (error "Boom")))
    (should (equal (mapcar #'car eglot-trx--configuration-handlers) '(a b c)))
    (cl-flet ((ask ()
                (eglot-handle-request
                 'srv 'workspace/configuration
                 :items [(:scopeUri "file:///p/a.ts" :section "x.y")
                         (:scopeUri "file:///p/a.ts" :section "x.z")
                         (:scopeUri "file:///p/u.ts" :section "x.z")
                         (:section "top")
                         (:section "x.w")
                         (:section "nope")])))
      (eglot-trx-test--with-config nil
        (eglot-trx-mode 1)
        (cl-letf (((symbol-function 'eglot--workspace-configuration-plist)
                   (lambda (_ path)
                     (if (equal path "/p/u.ts")
                         '(:x (:z 9))
                       '(:top 5 :x.w 7))))
                  ((symbol-function 'eglot-trx-enabled-for-server-p)
                   (lambda (name _) (memq name enabled))))
          ;; Handlers answer what the configuration does not set; the
          ;; configuration, including dotted sections, wins.  A
          ;; failing handler is skipped.
          (should (equal (ask) [1 2 9 5 7 nil]))
          (should (member '(srv "x.y" "/p/a.ts") calls))
          (should-not (member '(srv "x.z" "/p/u.ts") calls))
          ;; Only handlers of extensions enabled for the server.
          (setq enabled '(b))
          (should (equal (ask) [2 2 9 5 7 nil]))
          (setq enabled nil)
          (should (equal (ask) [nil nil 9 5 7 nil]))
          ;; With the mode off, only Eglot's answers.
          (setq enabled '(a b c))
          (eglot-trx-mode -1)
          (should (equal (ask) [nil nil nil 5 7 nil])))))
    ;; Registering again replaces, in place; removing.
    (eglot-trx-add-configuration-handler 'a #'ignore)
    (should (equal eglot-trx--configuration-handlers
                   (list (cons 'a #'ignore)
                         (assq 'b eglot-trx--configuration-handlers)
                         (assq 'c eglot-trx--configuration-handlers))))
    (eglot-trx-remove-configuration-handler 'b)
    (should (equal (mapcar #'car eglot-trx--configuration-handlers) '(a c)))))

(eglot-trx-define-extension eglot-trx-test-wsconf
  "Test extension contributing workspace configuration."
  :servers '("wsconf")
  :workspace-configuration (lambda (_) '(:ts (:a 2 :b 3) :other t)))

(eglot-trx-define-extension eglot-trx-test-wsconf-2
  "Second test extension contributing workspace configuration."
  :workspace-configuration (lambda (_) '(:ts (:b 4 :c 5))))

(ert-deftest eglot-trx-test-workspace-configuration ()
  (eglot-trx-test--with-config '((typescript-ts-mode eglot-trx-test-wsconf
                                                     eglot-trx-test-wsconf-2))
    (eglot-trx-mode 1)
    (cl-letf (((symbol-function 'eglot--project)
               (lambda (_) (cons 'transient temporary-file-directory))))
      (eglot-trx-test--with-server ("wsconf" nil '(typescript-ts-mode))
        (let ((eglot-workspace-configuration '(:ts (:a 1))))
          ;; The user's values win, then the earlier extension's.
          (should (equal (eglot--workspace-configuration-plist 'srv)
                         '(:ts (:a 1 :b 3 :c 5) :other t)))
          ;; workspace/configuration is answered from the merged
          ;; configuration, dotted sections included.
          (should (equal (eglot-handle-request
                          'srv 'workspace/configuration
                          :items [(:section "ts.a") (:section "ts.c")
                                  (:section "other") (:section "ts")])
                         [1 5 t (:a 1 :b 3 :c 5)]))
          ;; And so is workspace/didChangeConfiguration.
          (let (sent)
            (cl-letf (((symbol-function 'jsonrpc-notify)
                       (lambda (_ method params) (setq sent (list method params)))))
              (eglot-signal-didChangeConfiguration 'srv))
            (should (equal sent '(:workspace/didChangeConfiguration
                                  (:settings (:ts (:a 1 :b 3 :c 5)
                                              :other t)))))))
        ;; A function as the user's configuration, returning an alist.
        (let ((eglot-workspace-configuration (lambda (_) '((ts :b 0)))))
          (should (equal (eglot--workspace-configuration-plist 'srv)
                         '(:ts (:b 0 :a 2 :c 5) :other t))))
        (let ((eglot-workspace-configuration nil))
          (should (equal (eglot--workspace-configuration-plist 'srv)
                         '(:ts (:a 2 :b 3 :c 5) :other t)))))
      ;; Only extensions usable with the server contribute.
      (eglot-trx-test--with-server ("other" nil '(typescript-ts-mode))
        (let ((eglot-workspace-configuration nil))
          (should (equal (eglot--workspace-configuration-plist 'srv)
                         '(:ts (:b 4 :c 5))))))
      ;; Only for the modes they are enabled for.
      (eglot-trx-test--with-server ("wsconf" nil '(c-mode))
        (let ((eglot-workspace-configuration '(:ts (:a 1))))
          (should (equal (eglot--workspace-configuration-plist 'srv)
                         '(:ts (:a 1))))))
      ;; Turning the mode off removes the advice.
      (eglot-trx-mode -1)
      (should-not (advice-member-p #'eglot-trx--workspace-configuration-advice
                                   'eglot--workspace-configuration-plist))
      (eglot-trx-test--with-server ("wsconf" nil '(typescript-ts-mode))
        (let ((eglot-workspace-configuration '(:ts (:a 1))))
          (should (equal (eglot--workspace-configuration-plist 'srv)
                         '(:ts (:a 1)))))))))

;;;; Formatting options

(defvar eglot-trx-test--offset 9
  "Indentation step for `eglot-trx-test-formatting-options'.")

(ert-deftest eglot-trx-test-formatting-options ()
  (with-temp-buffer
    (setq-local tab-width 5 indent-tabs-mode t)
    (should (equal (eglot-trx-formatting-options)
                   '(:tabSize 5 :insertSpaces :json-false)))
    ;; `c-basic-offset' only counts in CC Mode buffers.
    (let ((c-basic-offset 3))
      (should (eql (eglot-trx-indent-offset) 5))))
  (with-temp-buffer
    (python-mode)
    (setq-local python-indent-offset 2 indent-tabs-mode nil)
    (should (equal (eglot-trx-formatting-options)
                   '(:tabSize 2 :insertSpaces t)))
    (let ((python (current-buffer)))
      (with-temp-buffer
        (should (equal (eglot-trx-formatting-options python)
                       '(:tabSize 2 :insertSpaces t)))))
    ;; A variable that is not an integer is skipped.
    (setq-local python-indent-offset nil tab-width 6)
    (should (eql (eglot-trx-indent-offset) 6))
    (let ((eglot-trx-indent-offset-variables
           '((python-base-mode . eglot-trx-test--unbound)
             (prog-mode . eglot-trx-test--offset))))
      (should (eql (eglot-trx-indent-offset) 9))))
  (with-temp-buffer
    (java-mode)
    (setq-local c-basic-offset 3)
    (should (eql (eglot-trx-indent-offset) 3))
    (setq-local c-basic-offset 'set-from-style tab-width 7)
    (should (eql (eglot-trx-indent-offset) 7))))

;;;; Code lenses

(defmacro eglot-trx-test--with-lenses (lenses &rest body)
  "Run BODY in a buffer showing the LSP code LENSES."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (insert "fn a() {}\n    fn b() {}\nfn c() {}\n")
     (setq eglot-trx--active '(code-lens))
     (cl-letf (((symbol-function 'eglot-trx-server-capable) #'ignore))
       (eglot-trx-code-lens--apply 'srv ,lenses))
     ,@body))

(defun eglot-trx-test--lens (line char title &optional command)
  "Return a CodeLens on LINE and CHAR with TITLE and COMMAND."
  `(:range (:start (:line ,line :character ,char)
            :end (:line ,line :character ,(1+ char)))
    :command (:title ,title :command ,(or command "cmd") :arguments [])))

(ert-deftest eglot-trx-test-code-lens-render ()
  (let ((eglot-trx-code-lens-display 'above)
        (eglot-trx-code-lens-indicator nil)
        (eglot-trx-code-lens-separator " | "))
    (eglot-trx-test--with-lenses
        (vector (eglot-trx-test--lens 1 7 "second")
                (eglot-trx-test--lens 1 4 "first")
                (eglot-trx-test--lens 2 0 "third")
                ;; Unresolved: not shown.
                '(:range (:start (:line 0 :character 0)
                          :end (:line 0 :character 1))))
      (let ((strings (mapcar (lambda (o)
                               (cons (line-number-at-pos (overlay-start o))
                                     (substring-no-properties
                                      (overlay-get o 'before-string))))
                             eglot-trx-code-lens--overlays)))
        (should (equal (sort strings)
                       '((2 . "    first | second\n") (3 . "third\n")))))
      ;; Edits move the lenses.
      (goto-char (point-min))
      (insert "\n")
      (eglot-trx-code-lens--render)
      (should (equal (sort (mapcar (lambda (o)
                                     (line-number-at-pos (overlay-start o)))
                                   eglot-trx-code-lens--overlays))
                     '(3 4)))
      (eglot-trx-code-lens--clear)
      (should-not (overlays-in (point-min) (point-max))))))

(ert-deftest eglot-trx-test-code-lens-end-of-line ()
  (let ((eglot-trx-code-lens-display 'end-of-line)
        (eglot-trx-code-lens-indicator nil))
    (eglot-trx-test--with-lenses (vector (eglot-trx-test--lens 0 0 "run"))
      (let ((o (car eglot-trx-code-lens--overlays)))
        (should (= (overlay-start o) (save-excursion (goto-char (point-min))
                                                     (line-end-position))))
        (should (equal (substring-no-properties (overlay-get o 'after-string))
                       " run"))))))

(ert-deftest eglot-trx-test-code-lens-execute ()
  (eglot-trx-test--with-lenses
      (vector (eglot-trx-test--lens 1 4 "first" "c1")
              (eglot-trx-test--lens 1 7 "second" "c2")
              (eglot-trx-test--lens 2 0 "third" "c3"))
    (let (executed)
      (cl-letf (((symbol-function 'eglot--current-server-or-lose)
                 (lambda () 'srv))
                ((symbol-function 'eglot-execute)
                 (lambda (_ cmd) (push (plist-get cmd :command) executed)))
                ((symbol-function 'completing-read)
                 (lambda (_ choices &rest _)
                   (should (equal (mapcar #'car choices) '("first" "second")))
                   "second")))
        (goto-char (point-min))
        (should-error (eglot-trx-code-lens-execute) :type 'user-error)
        (forward-line 1)
        (eglot-trx-code-lens-execute)
        (forward-line 1)
        (eglot-trx-code-lens-execute))
      (should (equal executed '("c3" "c2"))))))

(defun eglot-trx-test--range-lens (start end title)
  "Return a CodeLens from START to END, (LINE . CHAR) pairs, with TITLE."
  `(:range (:start (:line ,(car start) :character ,(cdr start))
            :end (:line ,(car end) :character ,(cdr end)))
    :command (:title ,title :command "cmd" :arguments [])))

(defun eglot-trx-test--lens-titles-at (line col)
  "Return the titles of the lenses that apply at LINE (from 0) and COL."
  (goto-char (point-min))
  (forward-line line)
  (move-to-column col)
  (mapcar #'eglot-trx-code-lens--title (eglot-trx-code-lens--at-point)))

(ert-deftest eglot-trx-test-code-lens-at-point ()
  (let ((eglot-trx-code-lens-display 'eldoc)
        (eglot-trx-code-lens-indicator nil))
    (eglot-trx-test--with-lenses
        (vector (eglot-trx-test--range-lens '(0 . 0) '(2 . 5) "outer")
                (eglot-trx-test--range-lens '(1 . 4) '(1 . 5) "inner"))
      ;; The lenses of the line win; elsewhere, the lens whose range
      ;; contains point.
      (should (equal (eglot-trx-test--lens-titles-at 0 3) '("outer")))
      (should (equal (eglot-trx-test--lens-titles-at 1 0) '("inner")))
      (should (equal (eglot-trx-test--lens-titles-at 2 2) '("outer")))
      (should-not (eglot-trx-test--lens-titles-at 2 8)))
    ;; Of nested ranges, the innermost (latest) one wins.
    (eglot-trx-test--with-lenses
        (vector (eglot-trx-test--range-lens '(0 . 0) '(2 . 9) "outer")
                (eglot-trx-test--range-lens '(1 . 4) '(2 . 9) "mid")
                (eglot-trx-test--range-lens '(1 . 7) '(1 . 8) "inner"))
      (should (equal (eglot-trx-test--lens-titles-at 2 2) '("mid" "inner")))
      ;; No overlays besides those of the indicators (none here).
      (should-not eglot-trx-code-lens--overlays))))

(ert-deftest eglot-trx-test-code-lens-defun-extent ()
  "A lens on a defun's line applies to the whole defun."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun a ()\n  1)\n\n(defun b ()\n  2)\n")
    (cl-flet ((pos (line col) (save-excursion (goto-char (point-min))
                                              (forward-line line)
                                              (+ (point) col))))
      (should (= (eglot-trx-code-lens--defun-end (pos 0 1)) (pos 2 0)))
      (should (= (eglot-trx-code-lens--defun-end (pos 3 7)) (pos 5 0)))
      ;; Not on a defun's line: none (not the next defun).
      (should-not (eglot-trx-code-lens--defun-end (pos 2 0)))
      (setq eglot-trx--active '(code-lens))
      (let ((eglot-trx-code-lens-indicator nil))
        (cl-letf (((symbol-function 'eglot-trx-server-capable) #'ignore))
          (eglot-trx-code-lens--apply
           'srv (vector (eglot-trx-test--lens 0 1 "run a")))))
      (should (equal (eglot-trx-test--lens-titles-at 1 2) '("run a")))
      (should-not (eglot-trx-test--lens-titles-at 3 2))))
  ;; Without defuns, the range alone counts.
  (with-temp-buffer
    (insert "fn a() {\n  1\n}\n")
    (should-not (eglot-trx-code-lens--defun-end 1))))

(ert-deftest eglot-trx-test-code-lens-eldoc ()
  (let ((eglot-trx-code-lens-display 'eldoc)
        (eglot-trx-code-lens-separator " | "))
    (eglot-trx-test--with-lenses
        (vector (eglot-trx-test--lens 1 4 "first")
                (eglot-trx-test--lens 1 7 "second"))
      (let (docs)
        (goto-char (point-min))
        (should-not (eglot-trx-code-lens--eldoc (lambda (d &rest _)
                                                  (push d docs))))
        (forward-line 1)
        (should (eglot-trx-code-lens--eldoc (lambda (d &rest _)
                                              (push d docs))))
        (should (equal docs '("first | second")))
        (should (eq (get-text-property 0 'face (car docs))
                    'eglot-trx-code-lens))
        ;; Silent when lenses are displayed otherwise.
        (let ((eglot-trx-code-lens-display 'above))
          (should-not (eglot-trx-code-lens--eldoc #'ignore)))))))

(ert-deftest eglot-trx-test-code-lens-indicator ()
  (let ((eglot-trx-code-lens-display 'eldoc)
        (eglot-trx-code-lens-indicator 'left-margin)
        (eglot-trx-code-lens-indicator-string "*"))
    (eglot-trx-test--with-lenses
        (vector (eglot-trx-test--lens 1 4 "first")
                (eglot-trx-test--lens 1 7 "second")
                (eglot-trx-test--lens 2 0 "third"))
      (let* ((ovs (sort (copy-sequence eglot-trx-code-lens--overlays)
                        :key #'overlay-start))
             (display (get-text-property
                       0 'display (overlay-get (car ovs) 'before-string))))
        (should (equal (mapcar (lambda (o) (line-number-at-pos
                                            (overlay-start o)))
                               ovs)
                       '(2 3)))
        (should (equal (car display) '(margin left-margin)))
        (should (equal (substring-no-properties (cadr display)) "*"))
        (should (equal (mapcar #'eglot-trx-code-lens--title
                               (get-text-property 0 'eglot-trx-code-lens-group
                                                  (cadr display)))
                       '("first" "second")))
        ;; Clicking the marker runs a lens of its line.
        (let (executed)
          (cl-letf (((symbol-function 'eglot--current-server-or-lose)
                     (lambda () 'srv))
                    ((symbol-function 'eglot-execute)
                     (lambda (_ cmd) (push (plist-get cmd :title) executed)))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _) "second")))
            (eglot-trx-code-lens-mouse-execute
             `(mouse-1 (,(selected-window) left-margin (0 . 0) 0
                        (,(cadr display) . 0) ,(overlay-start (car ovs))))))
          (should (equal executed '("second")))))
      ;; Above the line, the marker follows the newline.
      (let ((eglot-trx-code-lens-display 'above))
        (eglot-trx-code-lens--render)
        (let ((s (overlay-get (car eglot-trx-code-lens--overlays)
                              'before-string)))
          (should (= (length eglot-trx-code-lens--overlays) 2))
          (should (get-text-property (1- (length s)) 'display s))
          (should (string-suffix-p "\n " (substring-no-properties s)))))
      ;; The margin is widened, then given back.
      (setq-local left-margin-width 2)
      (eglot-trx-code-lens--margin-setup)
      (eglot-trx-code-lens--margin-setup)
      (should (= left-margin-width 3))
      (eglot-trx-code-lens--margin-teardown)
      (should (= left-margin-width 2))
      (let ((eglot-trx-code-lens-indicator nil))
        (eglot-trx-code-lens--margin-setup)
        (should (= left-margin-width 2))
        (eglot-trx-code-lens--render)
        (should-not eglot-trx-code-lens--overlays)))))

(ert-deftest eglot-trx-test-code-lens-header-line ()
  (let ((eglot-trx-code-lens-display 'header-line)
        (eglot-trx-code-lens-indicator nil))
    (eglot-trx-test--with-lenses (vector (eglot-trx-test--lens 1 4 "first"))
      (dolist (format '(nil "X" (:eval "Y")))
        (setq-local header-line-format format)
        (eglot-trx-code-lens--header-line-setup)
        (eglot-trx-code-lens--header-line-setup)
        (should (equal header-line-format
                       (append (and format (list format))
                               (list eglot-trx-code-lens--header-line-format))))
        (should (memq #'eglot-trx-code-lens--header-line-update
                      post-command-hook))
        (eglot-trx-code-lens--header-line-teardown)
        (should (equal header-line-format format))
        (should-not (memq #'eglot-trx-code-lens--header-line-update
                          post-command-hook)))
      (set-window-buffer nil (current-buffer))
      (set-window-point nil (point-min))
      (should (equal (eglot-trx-code-lens--header-line) ""))
      (set-window-point nil (save-excursion (goto-char (point-min))
                                            (forward-line 1)
                                            (point)))
      (let ((s (eglot-trx-code-lens--header-line)))
        (should (equal (substring-no-properties s) "first"))
        (should (get-text-property 0 'eglot-trx-code-lens s))))))

;;;;; Resolution

(defun eglot-trx-test--unresolved-lens (line char &optional data)
  "Return a CodeLens on LINE and CHAR without a command, with DATA."
  `(:range (:start (:line ,line :character ,char)
            :end (:line ,line :character ,(1+ char)))
    :data ,(or data line)))

(defmacro eglot-trx-test--with-resolving (&rest body)
  "Run BODY in a lens buffer with resolve requests captured.
In BODY, `requests' is a list (ID PARAMS SUCCESS-FN) of the resolve
requests made, latest first, `cancelled' the ids cancelled, and
`renders' the number of renders since BODY started."
  (declare (indent 0) (debug t))
  `(let ((eglot-trx-code-lens-display 'above)
         (eglot-trx-code-lens-indicator nil)
         (eglot-advertise-cancellation t)
         (requests nil) (cancelled nil) (renders 0) (next-id 0))
     (with-temp-buffer
       (insert "fn a() {}\nfn b() {}\nfn c() {}\nfn d() {}\n")
       (setq eglot-trx--active '(code-lens))
       (cl-letf* (((symbol-function 'eglot-trx-server-capable)
                   (lambda (_ &rest feats)
                     (equal feats '(:codeLensProvider :resolveProvider))))
                  ((symbol-function 'jsonrpc-running-p) (lambda (_) t))
                  ((symbol-function 'jsonrpc-notify)
                   (lambda (_ method params)
                     (should (eq method '$/cancelRequest))
                     (push (plist-get params :id) cancelled)))
                  ((symbol-function 'jsonrpc-async-request)
                   (lambda (_ method params &rest args)
                     (should (eq method :codeLens/resolve))
                     (push (list (cl-incf next-id) params
                                 (plist-get args :success-fn))
                           requests)
                     (list next-id nil)))
                  (render (symbol-function 'eglot-trx-code-lens--render))
                  ((symbol-function 'eglot-trx-code-lens--render)
                   (lambda () (cl-incf renders) (funcall render))))
         (unwind-protect (progn ,@body)
           (eglot-trx-code-lens--cancel-flush))))))

(defun eglot-trx-test--resolution (lens title)
  "Return LSP code LENS resolved with a command titled TITLE."
  (append lens `(:command (:title ,title :command "cmd"))))

(defun eglot-trx-test--shown ()
  "Return the lens titles of the overlays, in buffer order."
  (mapcar (lambda (o) (string-trim (substring-no-properties
                                    (overlay-get o 'before-string))))
          (sort (copy-sequence eglot-trx-code-lens--overlays)
                :key #'overlay-start)))

(ert-deftest eglot-trx-test-code-lens-resolve-batched ()
  "Resolutions arriving together are rendered once."
  (eglot-trx-test--with-resolving
    (let ((lenses (vconcat (mapcar (lambda (l)
                                     (eglot-trx-test--unresolved-lens l 0))
                                   '(0 1 2 3)))))
      (eglot-trx-code-lens--apply 'srv lenses)
      (should (= renders 1))
      (should (= (length requests) 4))
      (setq renders 0)
      (pcase-dolist (`(,_ ,params ,success) requests)
        (funcall success (eglot-trx-test--resolution
                          params (format "lens %s" (plist-get params :data)))))
      ;; Nothing rendered yet: one render is pending.
      (should (= renders 0))
      (should (timerp eglot-trx-code-lens--timer))
      (eglot-trx-code-lens--flush (current-buffer))
      (should (= renders 1))
      (should-not eglot-trx-code-lens--timer)
      (should (equal (eglot-trx-test--shown)
                     '("lens 0" "lens 1" "lens 2" "lens 3")))
      ;; A resolution that changes nothing renders nothing.
      (eglot-trx-code-lens--flush (current-buffer))
      (should (= renders 1)))))

(ert-deftest eglot-trx-test-code-lens-resolve-superseded ()
  "Resolutions for replaced lenses are cancelled and ignored."
  (eglot-trx-test--with-resolving
    (eglot-trx-code-lens--apply
     'srv (vector (eglot-trx-test--unresolved-lens 0 0 "old")))
    (let ((old (car requests)))
      (setq requests nil)
      (eglot-trx-code-lens--apply
       'srv (vector (eglot-trx-test--unresolved-lens 0 0 "new")))
      (should (equal cancelled (list (car old))))
      (setq renders 0)
      (funcall (nth 2 old) (eglot-trx-test--resolution (nth 1 old) "old"))
      (should-not eglot-trx-code-lens--timer)
      (should (= renders 0))
      (should-not (eglot-trx-test--shown))
      (pcase-let ((`(,_ ,params ,success) (car requests)))
        (funcall success (eglot-trx-test--resolution params "new")))
      (eglot-trx-code-lens--flush (current-buffer))
      (should (equal (eglot-trx-test--shown) '("new"))))
    ;; Turning the extension off cancels them too, and the pending render.
    (setq requests nil cancelled nil)
    (eglot-trx-code-lens--apply
     'srv (vector (eglot-trx-test--unresolved-lens 1 0)))
    (pcase-let ((`(,id ,params ,success) (car requests)))
      (eglot-trx-code-lens--disable)
      (should (equal cancelled (list id)))
      (setq renders 0)
      (funcall success (eglot-trx-test--resolution params "late"))
      (should-not eglot-trx-code-lens--timer)
      (should (= renders 0)))))

(ert-deftest eglot-trx-test-code-lens-resolve-reused ()
  "Lenses sent again unchanged keep their resolution without a request."
  (eglot-trx-test--with-resolving
    (let ((lenses (vector (eglot-trx-test--unresolved-lens 0 0)
                          (eglot-trx-test--unresolved-lens 2 0))))
      (eglot-trx-code-lens--apply 'srv lenses)
      (pcase-dolist (`(,_ ,params ,success) requests)
        (funcall success (eglot-trx-test--resolution
                          params (format "lens %s" (plist-get params :data)))))
      (eglot-trx-code-lens--flush (current-buffer))
      (setq requests nil)
      ;; After an edit, the server sends one lens unchanged and one moved.
      (goto-char (point-max))
      (insert "\n")
      (eglot-trx-code-lens--apply
       'srv (vector (eglot-trx-test--unresolved-lens 0 0)
                    (eglot-trx-test--unresolved-lens 3 0 2)))
      (should (equal (mapcar #'cadr requests)
                     (list (eglot-trx-test--unresolved-lens 3 0 2))))
      (should (equal (eglot-trx-test--shown) '("lens 0")))
      ;; Shown in a window, it is resolved again, and before it runs.
      (setq requests nil)
      (save-window-excursion
        (set-window-buffer nil (current-buffer))
        (eglot-trx-code-lens--flush (current-buffer))
        (should (equal (mapcar #'cadr requests)
                       (list (eglot-trx-test--unresolved-lens 0 0))))))
    (setq requests nil)
    (let ((executed nil))
      (cl-letf (((symbol-function 'eglot--current-server-or-lose)
                 (lambda () 'srv))
                ((symbol-function 'eglot--request)
                 (lambda (_ method params &rest _)
                   (should (eq method :codeLens/resolve))
                   (eglot-trx-test--resolution params "fresh")))
                ((symbol-function 'eglot-execute)
                 (lambda (_ cmd) (push (plist-get cmd :title) executed))))
        (eglot-trx-code-lens--apply
         'srv (vector (eglot-trx-test--unresolved-lens 0 0)))
        (should-not requests)
        (goto-char (point-min))
        (eglot-trx-code-lens-execute)
        (should (equal executed '("fresh")))))
    ;; After a refresh from the server, nothing is reused.
    (setq eglot-trx-code-lens--resolved nil)
    (eglot-trx-code-lens--apply
     'srv (vector (eglot-trx-test--unresolved-lens 0 0)))
    (should (= (length requests) 1))))

(ert-deftest eglot-trx-test-code-lens-groups-cached ()
  "The lenses are sorted once until they or the text change."
  (eglot-trx-test--with-lenses
      (vector (eglot-trx-test--lens 2 0 "third")
              (eglot-trx-test--lens 1 4 "first"))
    (let ((groups (eglot-trx-code-lens--groups)))
      (should (eq groups (eglot-trx-code-lens--groups)))
      (goto-char (point-min))
      (should-not (eglot-trx-code-lens--on-line))
      (forward-line 1)
      (should (equal (mapcar #'eglot-trx-code-lens--title
                             (eglot-trx-code-lens--on-line))
                     '("first")))
      (insert "x")
      (should-not (eq groups (eglot-trx-code-lens--groups))))))

;;;; Semantic tokens

(ert-deftest eglot-trx-test-semtok ()
  (let ((eglot-semantic-token-types '("class"))
        (eglot-semantic-token-modifiers '("readonly"))
        (eglot-trx--semtok-names nil))
    (unwind-protect
        (progn
          (eglot-trx-add-semtok 'one '(("trxTestType" . bold)
                                       ("class" . italic))
                                '(("trxTestModifier" . bold)))
          (eglot-trx-add-semtok 'two '(("trxTestType" . italic)) nil)
          (should (equal eglot-semantic-token-types '("class" "trxTestType")))
          (should (member "trxTestModifier" eglot-semantic-token-modifiers))
          ;; Eglot's own faces are not redirected; the first owner's
          ;; face is used.
          (should-not (get 'eglot-semantic-class 'face-alias))
          (should (eq (get 'eglot-semantic-trxTestType 'face-alias) 'bold))
          (should (facep 'eglot-semantic-trxTestType))
          ;; A name stays while an owner uses it.
          (eglot-trx-remove-semtok 'one)
          (should (equal eglot-semantic-token-types '("class" "trxTestType")))
          (should (equal eglot-semantic-token-modifiers '("readonly")))
          (eglot-trx-remove-semtok 'two)
          (should (equal eglot-semantic-token-types '("class")))
          (should-not eglot-trx--semtok-names))
      (put 'eglot-semantic-trxTestType 'face-alias nil)
      (put 'eglot-semantic-trxTestModifier 'face-alias nil))))

;;;; ty

(ert-deftest eglot-trx-test-ty-semtok-setup ()
  (let ((eglot-semantic-token-types '("class"))
        (eglot-semantic-token-modifiers '("readonly"))
        (eglot-trx--semtok-names nil)
        (ext (eglot-trx--extension 'ty/semantic-tokens)))
    (funcall (eglot-trx-extension-setup ext))
    (should (member "selfParameter" eglot-semantic-token-types))
    (should (member "escapeSequence" eglot-semantic-token-modifiers))
    (should (eq (get 'eglot-semantic-selfParameter 'face-alias)
                'eglot-trx-ty-self-parameter))
    (funcall (eglot-trx-extension-teardown ext))
    (should (equal eglot-semantic-token-types '("class")))
    (should (equal eglot-semantic-token-modifiers '("readonly")))))

;;;; zuban

(ert-deftest eglot-trx-test-zuban-init-options ()
  (eglot-trx-test--with-config '((python-base-mode zuban/workspace-diagnostics))
    (eglot-trx-mode 1)
    (cl-letf (((symbol-function 'eglot--major-modes)
               (lambda (_) '(python-ts-mode)))
              ((symbol-function 'eglot--saved-initargs) (lambda (_) nil))
              ((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
              ((symbol-function 'process-command)
               (lambda (_) '("/usr/bin/zuban" "server"))))
      (should (equal (eglot-initialization-options 'srv)
                     '(:diagnosticMode "workspace")))
      ;; The user's own options are kept alongside.
      (cl-letf (((symbol-function 'eglot--saved-initargs)
                 (lambda (_) '(:initializationOptions
                               (:typeCheckingMode "mypy")))))
        (should (equal (eglot-initialization-options 'srv)
                       '(:typeCheckingMode "mypy"
                         :diagnosticMode "workspace"))))
      ;; ty is left alone.
      (cl-letf (((symbol-function 'process-command)
                 (lambda (_) '("ty" "server"))))
        (should (hash-table-p (eglot-initialization-options 'srv)))))))

(ert-deftest eglot-trx-test-zuban-format-status ()
  (let ((status '(:version 1 :zubanVersion "0.11.2" :zubanPath "/bin/zuban"
                  :typeCheckingEnabled t :fileErrorsIgnoredReason nil
                  :mode "mypy")))
    (should (equal (eglot-trx-zuban--format-status status)
                   "Zuban 0.11.2\nExecutable: /bin/zuban\nMode: mypy
Type checking: enabled\nErrors in this file: reported\n"))
    (setq status (plist-put status :typeCheckingEnabled :json-false))
    (setq status (plist-put status :fileErrorsIgnoredReason "Because."))
    (should (string-match-p "Type checking: disabled\n.*ignored\n  Because\\.\n"
                            (eglot-trx-zuban--format-status status)))))

;;;; rust-analyzer

(ert-deftest eglot-trx-test-ra-client-capabilities ()
  (eglot-trx-test--with-config '((rust-ts-mode rust-analyzer/commands
                                               rust-analyzer/server-status
                                               rust-analyzer/code-lens))
    (eglot-trx-mode 1)
    (cl-letf (((symbol-function 'eglot--major-modes)
               (lambda (_) '(rust-ts-mode)))
              ((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
              ((symbol-function 'process-command)
               (lambda (_) '("rustup" "run" "stable" "rust-analyzer"))))
      (eglot-trx-test--with-fake-server srv
        (should (equal (plist-get (eglot-client-capabilities srv)
                                  :experimental)
                       '(:localDocs t :serverStatusNotification t
                         :commands (:commands ["rust-analyzer.runSingle"
                                               "rust-analyzer.showReferences"
                                               "rust-analyzer.gotoLocation"]))))
        ;; Other servers are left alone.
        (cl-letf (((symbol-function 'process-command)
                   (lambda (_) '("clangd"))))
          (should (hash-table-p (plist-get (eglot-client-capabilities srv)
                                           :experimental))))))))

(ert-deftest eglot-trx-test-ra-runnable-command ()
  ;; As sent by rust-analyzer 1.100.
  (let ((test '(:label "test tests::it_works" :kind "cargo"
                :args (:environment (:RUSTC_TOOLCHAIN "/tc")
                       :cwd "/p" :overrideCargo nil :workspaceRoot "/p"
                       :cargoArgs ["test" "--package" "proj" "--lib"]
                       :executableArgs ["tests::it_works" "--exact"])))
        (check '(:label "cargo check" :kind "cargo"
                 :args (:workspaceRoot "/w" :overrideCargo "my cargo"
                        :cargoArgs ["check"] :executableArgs []))))
    (should (equal (eglot-trx-rust-analyzer--runnable-command test)
                   '("cargo test --package proj --lib -- tests\\:\\:it_works --exact"
                     "/p/" ("RUSTC_TOOLCHAIN=/tc"))))
    (should (equal (eglot-trx-rust-analyzer--runnable-command check)
                   '("my\\ cargo check" "/w/" nil)))
    (should (equal (car (eglot-trx-rust-analyzer--runnable-command
                         '(:kind "shell" :args (:program "make"
                                                :args ["a"] :cwd "/s"))))
                   "make a"))
    (should-error (eglot-trx-rust-analyzer--runnable-command '(:kind "npm"))
                  :type 'user-error)))

(ert-deftest eglot-trx-test-ra-docs-url ()
  (let ((eglot-trx-rust-analyzer-prefer-local-docs t)
        (here (concat "file://" (expand-file-name "eglot-trx.el"
                                                  (file-name-directory
                                                   (locate-library "eglot-trx"))))))
    (should (equal (eglot-trx-rust-analyzer--docs-url "https://x") "https://x"))
    (should (equal (eglot-trx-rust-analyzer--docs-url
                    `(:web "https://x" :local ,here))
                   here))
    (should (equal (eglot-trx-rust-analyzer--docs-url
                    `(:web "https://x" :local ,here) t)
                   "https://x"))
    (should (equal (eglot-trx-rust-analyzer--docs-url
                    '(:web "https://x" :local "file:///no/such/file.html"))
                   "https://x"))))

(ert-deftest eglot-trx-test-ra-status-string ()
  (let ((eglot-trx-rust-analyzer-show-busy t))
    (should (equal (eglot-trx-rust-analyzer--status-string
                    '(:health "ok" :quiescent t))
                   ""))
    (should (equal (eglot-trx-rust-analyzer--status-string nil) ""))
    (should (equal (substring-no-properties
                    (eglot-trx-rust-analyzer--status-string
                     '(:health "ok" :quiescent :json-false)))
                   "ra:busy"))
    (let ((s (eglot-trx-rust-analyzer--status-string
              '(:health "error" :quiescent t :message "bad Cargo.toml"))))
      (should (equal (substring-no-properties s) "ra:error"))
      (should (string-match-p "bad Cargo.toml" (get-text-property 0 'help-echo s)))))
  (let ((eglot-trx-rust-analyzer-show-busy nil))
    (should (equal (eglot-trx-rust-analyzer--status-string
                    '(:health "ok" :quiescent :json-false))
                   ""))))

(defmacro eglot-trx-test--counting-mode-line-updates (var &rest body)
  "Run BODY with VAR counting `force-mode-line-update' calls.
The fake server `srv' manages one buffer; updates with an argument,
which redraw every window, are counted under :all."
  (declare (indent 1))
  (let ((buffer (make-symbol "buffer")))
    `(let ((,var (list :buffer 0 :all 0))
           (,buffer (generate-new-buffer " *managed*")))
       (unwind-protect
           (cl-letf (((symbol-function 'eglot--managed-buffers)
                      (lambda (_server) (list ,buffer)))
                     ((symbol-function 'force-mode-line-update)
                      (lambda (&optional all)
                        (cl-incf (plist-get ,var (if all :all :buffer))))))
             ,@body)
         (kill-buffer ,buffer)))))

(ert-deftest eglot-trx-test-ra-status-notification ()
  (let ((eglot-trx-rust-analyzer--status (make-hash-table :test #'eq))
        (eglot-trx-rust-analyzer-show-busy t)
        (inhibit-message t))
    (eglot-trx-test--counting-mode-line-updates updates
      (eglot-handle-notification 'srv 'experimental/serverStatus
                                 :health "warning" :quiescent t
                                 :message "proc macros failed")
      (should (equal (plist-get (gethash 'srv eglot-trx-rust-analyzer--status)
                                :message)
                     "proc macros failed"))
      (should (equal updates '(:buffer 1 :all 0)))
      ;; The same status again does not redraw.
      (eglot-handle-notification 'srv 'experimental/serverStatus
                                 :health "warning" :quiescent t
                                 :message "proc macros failed")
      (should (equal updates '(:buffer 1 :all 0)))
      ;; Neither does a change that is not shown: busy under a warning.
      (eglot-handle-notification 'srv 'experimental/serverStatus
                                 :health "warning" :quiescent :json-false
                                 :message "proc macros failed")
      (should (equal updates '(:buffer 1 :all 0)))
      ;; A changed message changes the help-echo.
      (eglot-handle-notification 'srv 'experimental/serverStatus
                                 :health "warning" :quiescent t
                                 :message "still failing")
      (should (equal updates '(:buffer 2 :all 0)))
      (eglot-handle-notification 'srv 'experimental/serverStatus
                                 :health "ok" :quiescent t)
      (should (equal updates '(:buffer 3 :all 0)))
      (eglot-handle-notification 'srv 'experimental/serverStatus
                                 :health "ok" :quiescent t)
      (should (equal updates '(:buffer 3 :all 0))))))

(ert-deftest eglot-trx-test-ra-status-mode-line ()
  (with-temp-buffer
    (let ((eglot-mode-line-format '(eglot-mode-line-session)))
      (eglot-trx-rust-analyzer--status-enable)
      (eglot-trx-rust-analyzer--status-enable)
      (should (equal eglot-mode-line-format
                     '(eglot-mode-line-session
                       eglot-trx-rust-analyzer-mode-line)))
      (eglot-trx-rust-analyzer--status-disable)
      (should (equal eglot-mode-line-format '(eglot-mode-line-session))))))

(ert-deftest eglot-trx-test-ra-syntax-tree ()
  (let ((source (generate-new-buffer " *src*")))
    (unwind-protect
        (with-temp-buffer
          (with-current-buffer source (insert "fn é() {}"))
          (eglot-trx-rust-analyzer--insert-syntax
           ;; "é" is two bytes, so `()' starts at byte 5.
           '(:type "Node" :kind "FN" :start [0 0 0] :end [10 0 9]
             :children [(:type "Token" :kind "IDENT" :start [3 0 3]
                         :end [5 0 4] :children [])
                        (:type "Token" :kind "L_PAREN" :start [5 0 4]
                         :end [6 0 5])])
           source 0)
          (should (equal (buffer-string)
                         "FN@1:0..1:9\n  IDENT@1:3..1:4 \"é\"\n  L_PAREN@1:4..1:5 \"(\"\n"))
          (goto-char (point-min))
          (forward-line 1)
          (let ((b (button-at (+ 2 (point)))))
            (should (= 4 (button-get b 'beg)))
            (should (= 5 (button-get b 'end)))))
      (kill-buffer source))))

;;;; jdtls

(defmacro eglot-trx-test--as-jdtls (&rest body)
  "Run BODY with the fake server `srv' looking like jdtls."
  (declare (indent 0) (debug t))
  `(cl-letf (((symbol-function 'eglot--server-info)
              (lambda (_) '(:name "JDT Language Server (Standard)")))
             ((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
             ((symbol-function 'process-command)
              (lambda (_) '("/opt/bin/jdtls" "--jvm-arg=-Xmx1G"))))
     ,@body))

(ert-deftest eglot-trx-test-jdtls-extensions-registered ()
  (dolist (name '(jdtls/semantic-tokens jdtls/class-files jdtls/code-lens
                  jdtls/prompts jdtls/status jdtls/commands
                  jdtls/format-settings))
    (should (eglot-trx-extension-p (eglot-trx--extension name))))
  (should (eq (eglot-trx--feature-for 'jdtls/status) 'eglot-trx-jdtls)))

(ert-deftest eglot-trx-test-jdtls-server-p ()
  (cl-letf (((symbol-function 'eglot--server-info) (lambda (_) nil))
            ((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
            ((symbol-function 'process-command)
             (lambda (_) '("java" "-jar" "/x/plugins/org.eclipse.equinox.launcher_1.7.jar"))))
    (should (eglot-trx-jdtls--server-p 'srv))
    (cl-letf (((symbol-function 'process-command) (lambda (_) '("clangd"))))
      (should-not (eglot-trx-jdtls--server-p 'srv))))
  (eglot-trx-test--as-jdtls
    (should (eglot-trx-jdtls--server-p 'srv))))

(ert-deftest eglot-trx-test-jdtls-init-options ()
  "Options of several extensions and the user's combine."
  (eglot-trx-test--with-config '((java-ts-mode jdtls/class-files jdtls/prompts
                                               jdtls/code-lens))
    (eglot-trx-mode 1)
    (eglot-trx-test--as-jdtls
      (cl-letf (((symbol-function 'eglot--major-modes)
                 (lambda (_) '(java-ts-mode)))
                ((symbol-function 'eglot--saved-initargs)
                 (lambda (_)
                   '(:initializationOptions
                     (:extendedClientCapabilities (:classFileContentsSupport
                                                   :json-false)
                      :settings (:java (:format (:enabled t)))
                      :bundles ["/b.jar"])))))
        (let* ((opts (eglot-initialization-options 'srv))
               (ext (plist-get opts :extendedClientCapabilities))
               (java (plist-get (plist-get opts :settings) :java)))
          ;; The user's value wins; the extensions' are added.
          (should (eq (plist-get ext :classFileContentsSupport) :json-false))
          (should (eq (plist-get ext :generateToStringPromptSupport) t))
          (should (eq (plist-get ext :executeClientCommandSupport) t))
          (should (equal (plist-get java :format) '(:enabled t)))
          (should (equal (plist-get java :referencesCodeLens) '(:enabled t)))
          (should (equal (plist-get java :implementationCodeLens) "all"))
          (should (equal (plist-get opts :bundles) ["/b.jar"])))))))

(ert-deftest eglot-trx-test-jdtls-class-file-name ()
  (should (equal (eglot-trx-jdtls--class-file-name
                  "jdt://contents/java.base/java.lang/String.java?=p/%5C/jdk%3Cjava.lang%28String.class")
                 "String.java"))
  (should (equal (eglot-trx-jdtls--class-file-name
                  "jdt://contents/rt.jar/java.util/Map%24Entry.class?=x")
                 "Map$Entry.java"))
  (should (equal (eglot-trx-jdtls--class-file-name
                  "jdt://jarentry/META-INF/MANIFEST.MF?=x")
                 "MANIFEST.MF"))
  (should (equal (eglot-trx-jdtls--class-file-name "jdt://contents/")
                 "Unknown.java")))

(ert-deftest eglot-trx-test-jdtls-class-files ()
  "jdt:// URIs map to files that are visited with the server's source."
  (let ((eglot-trx-jdtls--class-files (make-hash-table :test #'equal))
        (eglot-trx-jdtls--class-file-root nil)
        (uri "jdt://contents/java.base/java.lang/String.java?=a%3Cb")
        (requests nil)
        (auto-mode-alist nil))
    (eglot-trx-jdtls--class-files-setup)
    (unwind-protect
        (eglot-trx-test--as-jdtls
          (cl-letf (((symbol-function 'eglot-current-server) (lambda () 'srv))
                    ((symbol-function 'jsonrpc-running-p) (lambda (_) t))
                    ((symbol-function 'eglot--project)
                     (lambda (_) '(transient . "/proj/")))
                    ((symbol-function 'eglot--maybe-activate-editing-mode)
                     #'ignore)
                    ((symbol-function 'eglot-trx-server-capable)
                     (lambda (_ &rest caps)
                       (equal caps '(:workspace :textDocumentContent))))
                    ((symbol-function 'eglot-trx-jdtls--request)
                     (lambda (_ method params &rest args)
                       (should (eql (plist-get args :timeout)
                                    eglot-trx-jdtls-class-file-timeout))
                       (push (cons method params) requests)
                       '(:text "public final class String {}\n")))
                    ((symbol-function 'jsonrpc-async-request)
                     (lambda (_ method params &rest args)
                       (push (cons method params) requests)
                       (funcall (plist-get args :success-fn)
                                '(:text "public final class String {}\n// 2\n")))))
            (let* ((file (eglot-uri-to-path uri))
                   (dir (file-name-directory file)))
              (should (equal (file-name-nondirectory file) "String.java"))
              (should (string-prefix-p eglot-trx-jdtls--class-file-root file))
              (should (file-directory-p dir))
              ;; Stable, and mapped back.
              (should (equal (eglot-uri-to-path uri) file))
              (should (equal (eglot-path-to-uri file) uri))
              ;; Other URIs are left to Eglot.
              (cl-letf (((symbol-function 'eglot-current-server) #'ignore))
                (should (equal (eglot-uri-to-path "file:///a/b.java")
                               "/a/b.java"))
                (should (equal (eglot-path-to-uri "/a/b.java")
                               "file:///a/b.java")))
              ;; The file belongs to the server's project.
              (should (equal (let ((default-directory dir)) (project-current))
                             '(transient . "/proj/")))
              (let ((buffer (find-file-noselect file)))
                (unwind-protect
                    (with-current-buffer buffer
                      (should (equal (buffer-string)
                                     "public final class String {}\n"))
                      (should buffer-read-only)
                      (should-not (buffer-modified-p))
                      (should (equal requests
                                     `((:workspace/textDocumentContent
                                        :uri ,uri))))
                      (goto-char 5)
                      (revert-buffer)
                      (should (= 2 (length requests)))
                      (should (equal (buffer-string)
                                     "public final class String {}\n// 2\n"))
                      (should (= (point) 5))
                      (should buffer-read-only)
                      (should-not (buffer-modified-p)))
                  (kill-buffer buffer))))))
      (eglot-trx-jdtls--class-files-teardown)
      (eglot-trx-jdtls--delete-class-file-root))
    (should-not (advice-member-p #'eglot-trx-jdtls--uri-to-path
                                 'eglot-uri-to-path))))

(ert-deftest eglot-trx-test-jdtls-class-file-failure ()
  "A class file whose source cannot be fetched gets a note, not nothing."
  (cl-letf (((symbol-function 'eglot-trx-jdtls--class-file-entry)
             (lambda (_) (eglot-trx-jdtls--make-class-file :uri "jdt://x")))
            ((symbol-function 'eglot-trx-jdtls--class-file-contents)
             (lambda (_) (signal 'jsonrpc-error '("Timed out"))))
            ((symbol-function 'message) #'ignore))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/X.java")
      (should (eglot-trx-jdtls--visit-class-file))
      (should (string-search "Could not fetch" (buffer-string)))
      (should-not (buffer-modified-p))
      (setq buffer-file-name nil))))

(ert-deftest eglot-trx-test-jdtls-choose-many ()
  (let ((items '((:name "a" :sel t) (:name "b" :sel :json-false)
                 (:name "a" :sel t)))
        args)
    (cl-letf (((symbol-function 'completing-read-multiple)
               (lambda (prompt coll &rest rest)
                 (setq args (list prompt coll (nth 4 rest)))
                 '("b"))))
      (should (equal (eglot-trx-jdtls--choose-many
                      "Pick" items (lambda (i) (plist-get i :name))
                      (lambda (i) (eq t (plist-get i :sel))))
                     '((:name "b" :sel :json-false))))
      ;; Duplicate labels are told apart; picked items are the default.
      (should (equal (nth 1 args) '("*" "a" "b" "a <2>")))
      (should (equal (nth 2 args) "a;a <2>"))
      (should (string-match-p "Pick" (car args))))
    (cl-letf (((symbol-function 'completing-read-multiple)
               (lambda (&rest _) '("*"))))
      (should (equal (eglot-trx-jdtls--choose-many "Pick" items #'ignore)
                     items)))))

(ert-deftest eglot-trx-test-jdtls-to-string-prompt ()
  (let ((params '(:textDocument (:uri "file:///C.java")
                  :range (:start (:line 1 :character 0)
                          :end (:line 1 :character 0))))
        requests applied)
    (cl-letf (((symbol-function 'eglot-trx-jdtls--request)
               (lambda (_ method p)
                 (push (cons method p) requests)
                 (pcase method
                   (:java/checkToStringStatus
                    '(:type "C" :exists :json-false
                      :fields [(:name "x" :type "int" :isField t :isSelected t)
                               (:name "f" :type "int" :isField :json-false
                                :isSelected :json-false)]))
                   (:java/generateToString '(:changes (:file:///C.java []))))))
              ((symbol-function 'eglot-trx-jdtls--apply-edit)
               (lambda (_ edit) (setq applied edit)))
              ((symbol-function 'completing-read-multiple)
               (lambda (_ coll &rest rest)
                 (should (equal coll '("*" "x: int" "f(): int")))
                 (should (equal (nth 4 rest) "x: int"))
                 '("x: int" "f(): int"))))
      (eglot-trx-jdtls--to-string 'srv (list params))
      (should (equal applied '(:changes (:file:///C.java []))))
      (should (equal (cdr (assq :java/generateToString requests))
                     `(:context ,params
                       :fields [(:name "x" :type "int" :isField t :isSelected t)
                                (:name "f" :type "int" :isField :json-false
                                 :isSelected :json-false)]))))))

(ert-deftest eglot-trx-test-jdtls-client-command-request ()
  (let ((eglot-trx--client-commands nil))
    (eglot-trx-add-client-command
     "java.action.organizeImports.chooseImports"
     #'eglot-trx-jdtls--choose-imports)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_ coll &rest _)
                 (should (equal coll '("java.awt.List" "java.util.List")))
                 "java.util.List")))
      (should (equal (eglot-handle-request
                      'srv 'workspace/executeClientCommand
                      :command "java.action.organizeImports.chooseImports"
                      :arguments
                      ["file:///A.java"
                       [(:candidates [(:fullyQualifiedName "java.awt.List" :id "1")
                                      (:fullyQualifiedName "java.util.List" :id "2")]
                         :range (:start (:line 2 :character 4)
                                 :end (:line 2 :character 8)))]
                       :json-false])
                     [(:fullyQualifiedName "java.util.List" :id "2")])))
    ;; Unknown commands answer null.
    (should-not (eglot-handle-request 'srv 'workspace/executeClientCommand
                                      :command "_java.reloadBundles.command"
                                      :arguments []))
    ;; Quitting stops asking, keeping the choices made.
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (signal 'quit nil))))
      (should (equal (eglot-trx-jdtls--choose-imports
                      'srv '("u" [(:candidates [(:fullyQualifiedName "a.B")])]))
                     [])))))

(defun eglot-trx-test--offset-to-point-reference (offset)
  "The original `eglot-trx-jdtls--offset-to-point', one char at a time."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (while (and (> offset 0) (not (eobp)))
        (setq offset (- offset (if (> (char-after) #xFFFF) 2 1)))
        (forward-char))
      (point))))

(ert-deftest eglot-trx-test-jdtls-offset-to-point ()
  (with-temp-buffer
    ;; The emoji is two UTF-16 code units.
    (insert "a😀bc")
    (should (= (eglot-trx-jdtls--offset-to-point 0) 1))
    ;; Inside the emoji: after it.
    (should (= (eglot-trx-jdtls--offset-to-point 2) 3))
    (should (= (eglot-trx-jdtls--offset-to-point 3) 3))
    (should (= (eglot-trx-jdtls--offset-to-point 4) 4))
    (should (= (eglot-trx-jdtls--offset-to-point 99) (point-max))))
  ;; Agrees with the reference for every offset, from before the start
  ;; to past the end, and ignores narrowing.
  (dolist (text '("" "abc" "class A { int x; }\n" "é中x" "😀" "😀😀"
                  "a😀b中é😀\n😀c" "x𝔸y\U0010FFFFz"))
    (with-temp-buffer
      (insert text)
      (dolist (narrow (list nil (cons (min (point-max) 2) (point-max))))
        (save-restriction
          (when narrow (narrow-to-region (car narrow) (cdr narrow)))
          (dotimes (i (+ 4 (* 2 (length text))))
            (let ((offset (- i 1)))
              (should (equal (cons offset
                                   (eglot-trx-jdtls--offset-to-point offset))
                             (cons offset
                                   (eglot-trx-test--offset-to-point-reference
                                    offset)))))))))))

(ert-deftest eglot-trx-test-jdtls-status-mode-line-updates ()
  (let ((eglot-trx-jdtls--status (make-hash-table :test #'eq))
        (inhibit-message t))
    (eglot-trx-test--counting-mode-line-updates updates
      (eglot-handle-notification 'srv 'language/status
                                 :type "Starting" :message "10% Starting")
      (should (equal updates '(:buffer 1 :all 0)))
      ;; Repeated.
      (eglot-handle-notification 'srv 'language/status
                                 :type "Starting" :message "10% Starting")
      (should (equal updates '(:buffer 1 :all 0)))
      (eglot-handle-notification 'srv 'language/status
                                 :type "Starting" :message "45% Starting")
      (should (equal updates '(:buffer 2 :all 0)))
      (eglot-handle-notification 'srv 'language/status
                                 :type "ServiceReady" :message "ServiceReady")
      (should (equal updates '(:buffer 3 :all 0)))
      ;; Progress after starting is not shown.
      (dotimes (_ 5)
        (eglot-handle-notification 'srv 'language/status
                                   :type "Starting" :message "100% Refreshing"))
      (eglot-handle-notification 'srv 'language/status
                                 :type "ProjectStatus" :message "OK")
      (should (equal updates '(:buffer 3 :all 0)))
      (eglot-handle-notification 'srv 'language/status
                                 :type "ProjectStatus" :message "WARNING")
      (should (equal updates '(:buffer 4 :all 0))))))

(ert-deftest eglot-trx-test-jdtls-status ()
  (eglot-trx-test--counting-mode-line-updates _updates
    (let ((eglot-trx-jdtls--status (make-hash-table :test #'eq))
          (inhibit-message t))
      (should (equal (eglot-trx-jdtls--status-string nil) ""))
      (eglot-handle-notification 'srv 'language/status
                                 :type "Starting"
                                 :message "45% Starting Java Language Server")
      (should (equal (substring-no-properties
                      (eglot-trx-jdtls--status-string
                       (gethash 'srv eglot-trx-jdtls--status)))
                     "jdtls:45%"))
      (should-not (eglot-trx-jdtls-ready-p 'srv))
      (eglot-handle-notification 'srv 'language/status
                                 :type "ProjectStatus" :message "OK")
      (eglot-handle-notification 'srv 'language/status
                                 :type "ServiceReady" :message "ServiceReady")
      ;; Progress messages after starting are not shown.
      (eglot-handle-notification 'srv 'language/status
                                 :type "Starting" :message "100% Refreshing")
      (should (eglot-trx-jdtls-ready-p 'srv))
      (should (equal (eglot-trx-jdtls--status-string
                      (gethash 'srv eglot-trx-jdtls--status))
                     ""))
      (eglot-handle-notification 'srv 'language/status
                                 :type "ProjectStatus" :message "WARNING")
      (should (equal (substring-no-properties
                      (eglot-trx-jdtls--status-string
                       (gethash 'srv eglot-trx-jdtls--status)))
                     "jdtls:warning"))
      (eglot-handle-notification 'srv 'language/status
                                 :type "Error" :message "It broke")
      (let ((s (eglot-trx-jdtls--status-string
                (gethash 'srv eglot-trx-jdtls--status))))
        (should (equal (substring-no-properties s) "jdtls:error"))
        (should (equal (get-text-property 0 'help-echo s) "It broke"))))))

(ert-deftest eglot-trx-test-jdtls-format-settings ()
  (let ((source (generate-new-buffer " *java*")))
    (unwind-protect
        (eglot-trx-test--with-config '((java-ts-mode jdtls/format-settings))
          (eglot-trx-mode 1)
          (cl-letf (((symbol-function 'eglot--workspace-configuration-plist)
                     (lambda (&rest _)
                       '(:java.format.insertSpaces :json-false)))
                    ((symbol-function 'eglot-trx-enabled-for-server-p)
                     (lambda (name _) (eq name 'jdtls/format-settings)))
                    ((symbol-function 'find-buffer-visiting)
                     (lambda (f) (and (equal f "/p/A.java") source)))
                    ((symbol-function 'eglot-trx-indent-offset)
                     (lambda (&optional _) 3)))
            (with-current-buffer source (setq-local indent-tabs-mode nil))
            (should (equal (eglot-handle-request
                            'srv 'workspace/configuration
                            :items [(:scopeUri "file:///p/A.java"
                                     :section "java.format.tabSize")
                                    (:scopeUri "file:///p/A.java"
                                     :section "java.format.insertSpaces")
                                    (:scopeUri "file:///p/B.java"
                                     :section "java.format.tabSize")
                                    (:section "java.home")])
                           ;; The user's insertSpaces wins.
                           [3 :json-false nil nil]))
            ;; Not enabled: Eglot's answer.
            (cl-letf (((symbol-function 'eglot-trx-enabled-for-server-p)
                       #'ignore))
              (should (equal (eglot-handle-request
                              'srv 'workspace/configuration
                              :items [(:scopeUri "file:///p/A.java"
                                       :section "java.format.tabSize")])
                             [nil])))))
      (kill-buffer source))))

(ert-deftest eglot-trx-test-jdtls-semtok-setup ()
  (let ((eglot-semantic-token-types '("class"))
        (eglot-semantic-token-modifiers '("static"))
        (eglot-trx--semtok-names nil)
        (ext (eglot-trx--extension 'jdtls/semantic-tokens)))
    (funcall (eglot-trx-extension-setup ext))
    (should (member "record" eglot-semantic-token-types))
    (should (member "annotationMember" eglot-semantic-token-types))
    (should (member "private" eglot-semantic-token-modifiers))
    (should (eq (get 'eglot-semantic-recordComponent 'face-alias)
                'eglot-trx-jdtls-record-component))
    (funcall (eglot-trx-extension-teardown ext))
    (should (equal eglot-semantic-token-types '("class")))
    (should (equal eglot-semantic-token-modifiers '("static")))))

(ert-deftest eglot-trx-test-jdtls-contact ()
  (let* ((dir (make-temp-file "eglot-trx-jdtls" t))
         (home (file-name-as-directory dir))
         (process-environment (cons (concat "HOME=" home) process-environment))
         (warning-minimum-log-level :emergency)
         (warnings nil))
    (unwind-protect
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (_ msg &rest _) (push msg warnings))))
          (dolist (f '(".m2/repository/org/projectlombok/lombok/1.18.36/lombok-1.18.36.jar"
                       ".m2/repository/org/projectlombok/lombok/1.18.4/lombok-1.18.4.jar"
                       ".m2/repository/org/projectlombok/lombok/1.18.40/lombok-1.18.40-sources.jar"
                       "debug/plugin-0.53.jar"))
            (let ((file (expand-file-name f home)))
              (make-directory (file-name-directory file) t)
              (write-region "" nil file)))
          (should (equal (eglot-trx-jdtls--find-lombok)
                         (expand-file-name ".m2/repository/org/projectlombok/lombok/1.18.36/lombok-1.18.36.jar"
                                           home)))
          (let ((eglot-trx-jdtls-program "jdtls")
                (eglot-trx-jdtls-lombok 'auto)
                (eglot-trx-jdtls-jvm-args '("-XX:+UseZGC"))
                (eglot-trx-jdtls-bundles (list (expand-file-name "debug/plugin-*.jar" home)
                                               "/no/such/bundle.jar"))
                (eglot-trx-jdtls-initialization-options
                 '(:settings (:java (:home "/jdk")))))
            (should (equal (eglot-trx-jdtls-contact)
                           `("jdtls"
                             ,(concat "--jvm-arg=-javaagent:"
                                      (eglot-trx-jdtls--find-lombok))
                             "--jvm-arg=-XX:+UseZGC"
                             :initializationOptions
                             (:settings (:java (:home "/jdk"))
                              :bundles [,(expand-file-name "debug/plugin-0.53.jar"
                                                           home)]))))
            (should (equal warnings '("jdtls bundle /no/such/bundle.jar not found"))))
          (let ((eglot-trx-jdtls-lombok nil)
                (eglot-trx-jdtls-jvm-args nil)
                (eglot-trx-jdtls-bundles nil)
                (eglot-trx-jdtls-initialization-options nil))
            (should (equal (eglot-trx-jdtls-contact) '("jdtls")))))
      (delete-directory dir t))))

;;;; typescript

(defmacro eglot-trx-test--as-typescript (command &rest body)
  "Run BODY with the fake server `srv' started with COMMAND.
It has no serverInfo yet, as before initialization."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'eglot--server-info) (lambda (_) nil))
             ((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
             ((symbol-function 'process-command) (lambda (_) ,command)))
     ,@body))

(ert-deftest eglot-trx-test-typescript-extensions-registered ()
  (dolist (name '(typescript/semantic-tokens typescript/source-actions
                  typescript/source-definition typescript/project-info
                  typescript/code-lens typescript/inlay-hints
                  typescript/format-settings typescript/auto-close-tags))
    (should (eglot-trx-extension-p (eglot-trx--extension name))))
  (should (eq (eglot-trx--feature-for 'typescript/code-lens)
              'eglot-trx-typescript)))

(ert-deftest eglot-trx-test-range-region ()
  "Regions computed from line starts are those Eglot computes."
  (dolist (text '("" "\n" "one" "one\n" "a\U0001F600b\n\ncd\u00e9f\n\n" "x\n\ny"))
    (with-temp-buffer
      (insert text)
      (let ((starts (eglot-trx-line-starts)))
        (dotimes (line 6)
          (dotimes (character 6)
            (let ((range (list :start (list :line line :character character)
                               :end (list :line (1+ line) :character 1))))
              (should (equal (save-excursion
                               (eglot-trx-range-region starts range))
                             (eglot-range-region range))))))))))

(ert-deftest eglot-trx-test-ranges-keep-point ()
  "Showing links and inactive regions moves neither point nor narrowing."
  (require 'eglot-trx-gopls)
  (require 'eglot-trx-clangd)
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\n")
    (goto-char 10)
    (narrow-to-region 9 14)
    (cl-flet ((range (line beg end)
                (list :start (list :line line :character beg)
                      :end (list :line line :character end)))
              (regions (overlays)
                (sort (mapcar (lambda (o) (list (overlay-start o)
                                                (overlay-end o)))
                              overlays)))
              (check ()
                (should (= (point) 10))
                (should (equal (list (point-min) (point-max)) '(9 14)))))
      (eglot-trx-gopls--apply-links
       (vector (list :range (range 0 1 3)) (list :range (range 3 0 2))
               (list :range (range 1 2 2))))
      (check)
      (should (equal (regions eglot-trx-gopls--link-overlays)
                     '((2 4) (15 17))))
      (eglot-trx-gopls--apply-links [])
      (should-not eglot-trx-gopls--link-overlays)
      (setq eglot-trx-clangd--inactive-regions
            (list (range 1 0 2) (range 3 0 1)))
      (eglot-trx-clangd--show-inactive)
      (check)
      (should (equal (regions eglot-trx-clangd--inactive-overlays)
                     '((5 9) (15 20))))
      (cl-letf (((symbol-function 'eglot--current-server-or-lose) #'ignore)
                ((symbol-function 'eglot--TextDocumentIdentifier) #'ignore)
                ((symbol-function 'eglot--request)
                 (lambda (&rest _)
                   (vector (list :name "TestA" :kind 12 :range (range 2 0 5))))))
        (should (equal (eglot-trx-gopls--test-functions) '(("TestA" 9 . 14))))
        (check)))))

(ert-deftest eglot-trx-test-selection-chain ()
  "The ranges are found, innermost first, keeping point and narrowing."
  (require 'eglot-trx-selection)
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (goto-char 6)
    (narrow-to-region 5 8)
    (let ((response
           [(:range (:start (:line 1 :character 0) :end (:line 1 :character 3))
             :parent (:range (:start (:line 0 :character 1)
                              :end (:line 2 :character 5))))]))
      (cl-letf (((symbol-function 'eglot-current-server) #'ignore)
                ((symbol-function 'eglot--TextDocumentIdentifier) #'ignore)
                ((symbol-function 'eglot--request) (lambda (&rest _) response)))
        (should (equal (eglot-trx-selection--chain 6) '((5 . 8) (2 . 14))))
        (should (= (point) 6))
        (should (equal (list (point-min) (point-max)) '(5 8)))
        (setq response [])
        (should-not (eglot-trx-selection--chain 6))))))

(ert-deftest eglot-trx-test-typescript-auto-insert-point ()
  "The closing tag goes after point, which stays, also when narrowed."
  (require 'eglot-trx-typescript)
  (with-temp-buffer
    (insert "// x\n<div>\n")
    (goto-char 11)
    (narrow-to-region 6 11)
    (cl-letf (((symbol-function 'eglot--snippet-expansion-fn) #'ignore))
      (eglot-trx-typescript--auto-insert
       '(:_vs_textEditFormat 2
         :_vs_textEdit (:newText "$0</div>"
                        :range (:start (:line 1 :character 5)
                                :end (:line 1 :character 5))))))
    (should (= (point) 11))
    (should (equal (buffer-string) "<div></div>"))))

(ert-deftest eglot-trx-test-typescript-server-p ()
  (dolist (cmd '(("tsc" "--lsp" "--stdio")
                 ("/opt/node/bin/tsc" "--lsp" "--stdio")
                 ("npx" "tsc" "--lsp" "--stdio")
                 ("tsgo" "--lsp" "--stdio")))
    (eglot-trx-test--as-typescript cmd
      (should (eglot-trx-typescript--server-p 'srv))))
  (dolist (cmd '(("tsc" "--watch")
                 ("typescript-language-server" "--stdio")
                 ("rass" "ts")))
    (eglot-trx-test--as-typescript cmd
      (should-not (eglot-trx-typescript--server-p 'srv))))
  ;; Once initialized, by its name.
  (eglot-trx-test--as-typescript '("wrapper")
    (cl-letf (((symbol-function 'eglot--server-info)
               (lambda (_) '(:name "typescript" :version "7.1.2"))))
      (should (eglot-trx-typescript--server-p 'srv)))))

(ert-deftest eglot-trx-test-typescript-init-options ()
  (eglot-trx-test--with-config '((typescript-ts-base-mode typescript/code-lens))
    (eglot-trx-mode 1)
    (eglot-trx-test--as-typescript '("tsc" "--lsp" "--stdio")
      (cl-letf (((symbol-function 'eglot--major-modes)
                 (lambda (_) '(tsx-ts-mode)))
                ((symbol-function 'eglot--saved-initargs) (lambda (_) nil)))
        (should (equal (eglot-initialization-options 'srv)
                       '(:codeLensShowLocationsCommandName
                         "eglot-trx.typescript.showLocations")))
        ;; The user's options are kept, and win.
        (cl-letf (((symbol-function 'eglot--saved-initargs)
                   (lambda (_) '(:initializationOptions
                                 (:codeLensShowLocationsCommandName "mine"
                                  :disablePushDiagnostics t)))))
          (should (equal (eglot-initialization-options 'srv)
                         '(:codeLensShowLocationsCommandName "mine"
                           :disablePushDiagnostics t)))))
      ;; Other servers are left alone.
      (cl-letf (((symbol-function 'eglot--major-modes)
                 (lambda (_) '(typescript-ts-mode)))
                ((symbol-function 'eglot--saved-initargs) (lambda (_) nil))
                ((symbol-function 'process-command)
                 (lambda (_) '("typescript-language-server" "--stdio"))))
        (should (hash-table-p (eglot-initialization-options 'srv)))))))

(ert-deftest eglot-trx-test-typescript-code-lens-configuration ()
  (cl-flet ((conf (refs impls)
              (let ((eglot-trx-typescript-references-code-lens refs)
                    (eglot-trx-typescript-implementations-code-lens impls))
                (plist-get (eglot-trx-typescript--code-lens-configuration 'srv)
                           :js/ts))))
    (should (equal (conf t t)
                   '(:referencesCodeLens (:enabled t :showOnAllFunctions
                                                   :json-false)
                     :implementationsCodeLens
                     (:enabled t :showOnInterfaceMethods :json-false
                      :showOnAllClassMethods :json-false))))
    (should (equal (conf 'all-functions '(class-methods))
                   '(:referencesCodeLens (:enabled t :showOnAllFunctions t)
                     :implementationsCodeLens
                     (:enabled t :showOnInterfaceMethods :json-false
                      :showOnAllClassMethods t))))
    (should (equal (conf nil nil)
                   '(:referencesCodeLens (:enabled :json-false
                                          :showOnAllFunctions :json-false)
                     :implementationsCodeLens
                     (:enabled :json-false :showOnInterfaceMethods :json-false
                      :showOnAllClassMethods :json-false))))))

(ert-deftest eglot-trx-test-typescript-inlay-hints-configuration ()
  (cl-flet ((conf (hints)
              (let ((eglot-trx-typescript-inlay-hints hints))
                (thread-first (eglot-trx-typescript--inlay-hints-configuration
                               'srv)
                              (plist-get :js/ts)
                              (plist-get :inlayHints)))))
    (should (equal (conf '(parameter-names variable-types))
                   '(:parameterNames (:enabled "all")
                     :parameterTypes (:enabled :json-false)
                     :variableTypes (:enabled t)
                     :propertyDeclarationTypes (:enabled :json-false)
                     :functionLikeReturnTypes (:enabled :json-false)
                     :enumMemberValues (:enabled :json-false))))
    (should (equal (plist-get (conf '(literal-parameter-names return-types))
                              :parameterNames)
                   '(:enabled "literals")))
    (should (equal (plist-get (conf nil) :parameterNames) '(:enabled "none")))
    (should (cl-every (lambda (v) (or (stringp v) (not (eq t (plist-get v :enabled)))))
                      (cl-loop for (_ v) on (conf nil) by #'cddr collect v)))))

(ert-deftest eglot-trx-test-typescript-workspace-configuration ()
  "The extensions' settings merge, under the user's."
  (let ((buffer (generate-new-buffer " *ts*")))
    (unwind-protect
        (eglot-trx-test--with-config '((typescript-ts-base-mode
                                        typescript/code-lens
                                        typescript/inlay-hints
                                        typescript/format-settings))
          (eglot-trx-mode 1)
          (with-current-buffer buffer
            (setq-local indent-tabs-mode nil))
          (cl-letf (((symbol-function 'eglot--project)
                     (lambda (_) (cons 'transient temporary-file-directory)))
                    ((symbol-function 'eglot--managed-buffers)
                     (lambda (_) (list buffer)))
                    ((symbol-function 'eglot-trx-indent-offset)
                     (lambda (&optional _) 2)))
            (eglot-trx-test--with-server
                ("typescript" '(:codeLensProvider (:resolveProvider t)
                                :inlayHintProvider t)
                 '(typescript-ts-mode tsx-ts-mode))
              (let* ((eglot-trx-typescript-inlay-hints '(variable-types))
                     (eglot-workspace-configuration
                      '(:js/ts (:referencesCodeLens (:enabled :json-false))
                        :editor (:insertSpaces :json-false))))
                (let* ((conf (eglot--workspace-configuration-plist 'srv))
                       (js/ts (plist-get conf :js/ts)))
                  (should (equal (plist-get js/ts :referencesCodeLens)
                                 '(:enabled :json-false
                                   :showOnAllFunctions :json-false)))
                  (should (eq t (thread-first js/ts
                                              (plist-get :implementationsCodeLens)
                                              (plist-get :enabled))))
                  (should (eq t (thread-first js/ts
                                              (plist-get :inlayHints)
                                              (plist-get :variableTypes)
                                              (plist-get :enabled))))
                  (should (equal (plist-get conf :editor)
                                 '(:insertSpaces :json-false :tabSize 2))))
                ;; And they answer workspace/configuration.
                (should (equal (aref (eglot-handle-request
                                      'srv 'workspace/configuration
                                      :items [(:section "editor")])
                                     0)
                               '(:insertSpaces :json-false :tabSize 2)))))
            ;; Not for other servers.
            (eglot-trx-test--with-server ("vtsls" '(:codeLensProvider t)
                                          '(typescript-ts-mode))
              (let ((eglot-workspace-configuration nil))
                (should-not (eglot--workspace-configuration-plist 'srv))))))
      (kill-buffer buffer))))

(ert-deftest eglot-trx-test-typescript-format-buffer ()
  (let ((a (generate-new-buffer " *a*"))
        (b (generate-new-buffer " *b*")))
    (unwind-protect
        (cl-letf (((symbol-function 'eglot--managed-buffers)
                   (lambda (_) (list a b)))
                  ((symbol-function 'eglot-current-server) (lambda () 'srv)))
          (with-current-buffer b
            (cl-letf (((symbol-function 'eglot-managed-p) (lambda () t)))
              (should (eq (eglot-trx-typescript--format-buffer 'srv) b))
              (should (eq (eglot-trx-typescript--format-buffer 'other) a))))
          (with-temp-buffer
            (should (eq (eglot-trx-typescript--format-buffer 'srv) a)))
          (cl-letf (((symbol-function 'eglot--managed-buffers) #'ignore))
            (should-not (eglot-trx-typescript--format-configuration 'srv))))
      (kill-buffer a)
      (kill-buffer b))))

(ert-deftest eglot-trx-test-typescript-format-advice ()
  (with-temp-buffer
    (setq-local tab-width 8)
    (cl-letf (((symbol-function 'eglot-trx-indent-offset)
               (lambda (&optional _) 2)))
      (let ((orig (lambda (&rest args) (cons tab-width args))))
        ;; Not active: Eglot's tab-width.
        (should (equal (eglot-trx-typescript--format-advice orig 1 2)
                       '(8 1 2)))
        (setq eglot-trx--active '(typescript/format-settings))
        (should (equal (eglot-trx-typescript--format-advice orig 1 2)
                       '(2 1 2)))
        (should (= tab-width 8))))))

(ert-deftest eglot-trx-test-typescript-show-locations ()
  (let ((eglot-trx--client-commands nil)
        shown)
    (funcall (eglot-trx-extension-setup
              (eglot-trx--extension 'typescript/code-lens)))
    (cl-letf (((symbol-function 'eglot-trx-show-locations)
               (lambda (locs what) (setq shown (list locs what)))))
      (eglot-execute 'srv '(:title "2 references"
                            :command "eglot-trx.typescript.showLocations"
                            :arguments ["file:///a.ts" (:line 0 :character 3)
                                        [(:uri "file:///b.ts" :range r)]]))
      (should (equal shown '([(:uri "file:///b.ts" :range r)] "location"))))
    (funcall (eglot-trx-extension-teardown
              (eglot-trx--extension 'typescript/code-lens)))
    (should-not eglot-trx--client-commands)))

(ert-deftest eglot-trx-test-typescript-source-actions ()
  (with-temp-buffer
    (let ((eglot-trx--active '(typescript/source-actions))
          requested executed confirm)
      (cl-letf (((symbol-function 'eglot--current-server-or-lose)
                 (lambda () 'srv))
                ((symbol-function 'eglot-code-actions)
                 (lambda (_beg _end kind &rest _)
                   (push kind requested)
                   (unless (equal kind "source.fixAll.ts")
                     (list (list :title kind :kind kind)))))
                ((symbol-function 'eglot-execute)
                 (lambda (_ action)
                   (push (list (plist-get action :kind)
                               eglot-confirm-server-edits)
                         executed))))
        (eglot-trx-typescript-sort-imports)
        (should (equal requested '("source.sortImports.ts")))
        (should (equal (caar executed) "source.sortImports.ts"))
        (eglot-trx-typescript-organize-imports)
        (eglot-trx-typescript-remove-unused-imports)
        (should (equal (car requested) "source.removeUnusedImports.ts"))
        (should (equal (cadr requested) "source.organizeImports.ts"))
        ;; Nothing offered: say so.
        (setq executed nil)
        (let (said)
          (cl-letf (((symbol-function 'message)
                     (lambda (&rest args) (setq said (apply #'format args)))))
            (eglot-trx-typescript-fix-all))
          (should (equal said "Nothing to fix")))
        (should-not executed)
        ;; Before saving: in order, without confirmation.
        (setq requested nil executed nil)
        (let ((eglot-trx-typescript-source-actions-on-save
               '(remove-unused-imports fix-all sort-imports))
              (eglot-confirm-server-edits t))
          (eglot-trx-typescript--before-save)
          (setq confirm eglot-confirm-server-edits))
        (should (equal (reverse requested)
                       '("source.removeUnusedImports.ts" "source.fixAll.ts"
                         "source.sortImports.ts")))
        (should (equal (reverse executed)
                       '(("source.removeUnusedImports.ts" nil)
                         ("source.sortImports.ts" nil))))
        (should (eq confirm t))
        ;; Not when inactive.
        (setq requested nil)
        (let ((eglot-trx--active nil)
              (eglot-trx-typescript-source-actions-on-save '(fix-all)))
          (eglot-trx-typescript--before-save)
          (should-error (eglot-trx-typescript-fix-all) :type 'user-error))
        (should-not requested)))))

(ert-deftest eglot-trx-test-typescript-source-actions-timeout ()
  "Before saving, the source actions share one time limit."
  (with-temp-buffer
    (let ((eglot-trx--active '(typescript/source-actions))
          (eglot-trx-typescript-source-actions-on-save
           '(sort-imports fix-all organize-imports))
          (eglot-trx-typescript-source-actions-timeout 0.1)
          (applied nil) (said nil) (start (float-time)))
      (cl-letf (((symbol-function 'eglot-trx-typescript--apply-source-action)
                 (lambda (name)
                   (if (eq name 'fix-all)
                       ;; As `jsonrpc-request' waits.
                       (while (< (- (float-time) start) 5)
                         (accept-process-output nil 30))
                     (push name applied))))
                ((symbol-function 'message)
                 (lambda (&rest args) (setq said (apply #'format args)))))
        (eglot-trx-typescript--before-save)
        (should (< (- (float-time) start) 3))
        (should (equal applied '(sort-imports)))
        (should (string-suffix-p "saving without fix-all, organize-imports"
                                 said))))))

(ert-deftest eglot-trx-test-typescript-source-actions-hook ()
  (with-temp-buffer
    (let ((ext (eglot-trx--extension 'typescript/source-actions)))
      (funcall (eglot-trx-extension-enable ext))
      (should (memq #'eglot-trx-typescript--before-save before-save-hook))
      (funcall (eglot-trx-extension-disable ext))
      (should-not (memq #'eglot-trx-typescript--before-save before-save-hook)))))

(ert-deftest eglot-trx-test-typescript-source-definition ()
  (with-temp-buffer
    (let ((eglot-trx--active '(typescript/source-definition))
          sent shown)
      (cl-letf (((symbol-function 'eglot--current-server-or-lose)
                 (lambda () 'srv))
                ((symbol-function 'eglot--TextDocumentPositionParams)
                 (lambda () '(:textDocument (:uri "file:///a.ts")
                              :position (:line 1 :character 2))))
                ((symbol-function 'eglot--request)
                 (lambda (_ method params &rest _)
                   (setq sent (list method params))
                   [(:uri "file:///node_modules/x/index.js" :range r)]))
                ((symbol-function 'eglot-trx-show-locations)
                 (lambda (locs what) (setq shown (list locs what)))))
        (eglot-trx-typescript-find-source-definition)
        (should (equal sent '(:custom/textDocument/sourceDefinition
                              (:textDocument (:uri "file:///a.ts")
                               :position (:line 1 :character 2)))))
        (should (equal shown '([(:uri "file:///node_modules/x/index.js"
                                 :range r)]
                               "source definition")))))))

(ert-deftest eglot-trx-test-typescript-visit-tsconfig ()
  (let* ((dir (make-temp-file "eglot-trx-ts" t))
         (config (expand-file-name "tsconfig.json" dir))
         (result `(:configFilePath ,config))
         sent)
    (unwind-protect
        (with-temp-buffer
          (setq eglot-trx--active '(typescript/project-info))
          (write-region "{}\n" nil config)
          (cl-letf (((symbol-function 'eglot--current-server-or-lose)
                     (lambda () 'srv))
                    ((symbol-function 'eglot--TextDocumentIdentifier)
                     (lambda () '(:uri "file:///a.ts")))
                    ((symbol-function 'eglot--request)
                     (lambda (_ method params &rest _)
                       (setq sent (list method params))
                       result)))
            (let ((inhibit-message t))
              (eglot-trx-typescript-visit-tsconfig t))
            (should (equal sent '(:custom/projectInfo
                                  (:textDocument (:uri "file:///a.ts")))))
            (save-window-excursion
              (eglot-trx-typescript-visit-tsconfig)
              (should (equal buffer-file-name config))
              (kill-buffer))
            ;; An inferred project.
            (setq result '(:configFilePath ""))
            (should-error (eglot-trx-typescript-visit-tsconfig)
                          :type 'user-error)))
      (delete-directory dir t))))

(ert-deftest eglot-trx-test-typescript-auto-insert ()
  (with-temp-buffer
    (insert "x = <div>;")
    (goto-char 10)
    (let ((edit (lambda (text format)
                  `(:_vs_textEditFormat ,format
                    :_vs_textEdit (:range (:start (:line 0 :character 9)
                                           :end (:line 0 :character 9))
                                   :newText ,text)))))
      ;; The closing tag follows point.
      (eglot-trx-typescript--auto-insert (funcall edit "$0</div>" 2))
      (should (equal (buffer-string) "x = <div></div>;"))
      (should (= (point) 10))
      ;; Escapes are undone.
      (eglot-trx-typescript--auto-insert (funcall edit "$0</a\\$b>" 2))
      (should (equal (buffer-string) "x = <div></a$b></div>;"))
      ;; Plain text.
      (eglot-trx-typescript--auto-insert (funcall edit "$0" 1))
      (should (equal (buffer-string) "x = <div>$0</a$b></div>;"))
      (should (= (point) 10)))))

(ert-deftest eglot-trx-test-typescript-auto-close-request ()
  (let (sent success)
    (cl-flet ((type (file text &optional then)
                ;; Type TEXT in a buffer visiting FILE, run THEN, then
                ;; answer the request with a closing tag.
                (with-temp-buffer
                  (setq buffer-file-name (expand-file-name file "/p/"))
                  (setq sent nil)
                  (insert text)
                  (let ((last-command-event (aref text (1- (length text)))))
                    (eglot-trx-typescript--post-self-insert))
                  (when then (funcall then))
                  (when sent
                    (funcall success
                             '(:_vs_textEditFormat 2
                               :_vs_textEdit
                               (:range (:start (:line 0 :character 7)
                                        :end (:line 0 :character 7))
                                :newText "$0</a>"))))
                  (prog1 (list sent (buffer-string) (point))
                    (setq buffer-file-name nil)))))
      (cl-letf (((symbol-function 'eglot-server-capable)
                 (lambda (&rest caps)
                   (and (equal caps '(:_vs_onAutoInsertProvider
                                      :_vs_triggerCharacters))
                        [">"])))
                ((symbol-function 'eglot-current-server) (lambda () 'srv))
                ((symbol-function 'eglot--signal-textDocument/didChange)
                 #'ignore)
                ((symbol-function 'eglot--TextDocumentIdentifier)
                 (lambda () '(:uri "file:///p/v.tsx")))
                ((symbol-function 'jsonrpc-async-request)
                 (lambda (_ method params &rest args)
                   (setq sent (list method params)
                         success (plist-get args :success-fn)))))
        (pcase-let ((`(,req ,text ,pt) (type "v.tsx" "x = <a>")))
          (should (equal req '(:textDocument/_vs_onAutoInsert
                               (:_vs_textDocument (:uri "file:///p/v.tsx")
                                :_vs_position (:line 0 :character 7)
                                :_vs_ch ">"))))
          ;; The closing tag follows point.
          (should (equal text "x = <a></a>"))
          (should (= pt 8)))
        ;; Not after arrows, other characters, or in .ts files.
        (should-not (car (type "v.tsx" "f = () =>")))
        (should-not (car (type "v.tsx" "x = <a")))
        (should-not (car (type "v.ts" "x = <a>")))
        (should-not (car (type "v.d.mts" "x = <a>")))
        (should (equal (cdr (type "v.jsx" "x = <a>")) '("x = <a></a>" 8)))
        ;; Not when the buffer changed meanwhile.
        (pcase-let ((`(,req ,text ,_)
                     (type "w.tsx" "x = <a>" (lambda () (insert " ")))))
          (should req)
          (should (equal text "x = <a> ")))))))

(ert-deftest eglot-trx-test-typescript-semtok-setup ()
  (let ((eglot-semantic-token-types '("class"))
        (eglot-semantic-token-modifiers '("readonly"))
        (eglot-trx--semtok-names nil)
        (ext (eglot-trx--extension 'typescript/semantic-tokens)))
    (funcall (eglot-trx-extension-setup ext))
    (should (equal eglot-semantic-token-types '("class")))
    (should (equal eglot-semantic-token-modifiers '("readonly" "local")))
    (should (eq (get 'eglot-semantic-local 'face-alias)
                'eglot-trx-typescript-local))
    (funcall (eglot-trx-extension-teardown ext))
    (should (equal eglot-semantic-token-modifiers '("readonly")))))

;;;; clangd

(defmacro eglot-trx-test--as-clangd (command &rest body)
  "Run BODY with the fake server `srv' started with COMMAND.
It has no serverInfo yet, as before initialization."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'eglot--server-info) (lambda (_) nil))
             ((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
             ((symbol-function 'process-command) (lambda (_) ,command)))
     ,@body))

(ert-deftest eglot-trx-test-clangd-extensions-registered ()
  (dolist (name '(clangd/semantic-tokens clangd/inactive-regions
                  clangd/file-status clangd/commands clangd/debug))
    (should (eglot-trx-extension-p (eglot-trx--extension name))))
  (should (eq (eglot-trx--feature-for 'clangd/debug) 'eglot-trx-clangd)))

(ert-deftest eglot-trx-test-clangd-server-p ()
  (dolist (cmd '(("clangd") ("/usr/bin/clangd" "--background-index")
                 ("clangd-18") ("/usr/lib/llvm-19/bin/clangd-19.1")))
    (eglot-trx-test--as-clangd cmd
      (should (eglot-trx-clangd--server-p 'srv))))
  (dolist (cmd '(("ccls") ("clangd-wrapper") ("clang-format")))
    (eglot-trx-test--as-clangd cmd
      (should-not (eglot-trx-clangd--server-p 'srv))))
  ;; Once initialized, by its name.
  (eglot-trx-test--as-clangd '("wrapper")
    (cl-letf (((symbol-function 'eglot--server-info)
               (lambda (_) '(:name "clangd" :version "23.1.7"))))
      (should (eglot-trx-clangd--server-p 'srv)))))

(ert-deftest eglot-trx-test-clangd-init-options ()
  (eglot-trx-test--with-config '((c-mode clangd/file-status))
    (eglot-trx-mode 1)
    (eglot-trx-test--as-clangd '("clangd")
      (cl-letf (((symbol-function 'eglot--major-modes) (lambda (_) '(c-mode)))
                ((symbol-function 'eglot--saved-initargs) (lambda (_) nil)))
        (should (equal (eglot-initialization-options 'srv)
                       '(:clangdFileStatus t)))
        ;; The user's options are kept.
        (cl-letf (((symbol-function 'eglot--saved-initargs)
                   (lambda (_) '(:initializationOptions
                                 (:fallbackFlags ["-std=c23"])))))
          (should (equal (eglot-initialization-options 'srv)
                         '(:fallbackFlags ["-std=c23"]
                           :clangdFileStatus t)))))
      ;; Other servers are left alone.
      (cl-letf (((symbol-function 'eglot--major-modes) (lambda (_) '(c-mode)))
                ((symbol-function 'eglot--saved-initargs) (lambda (_) nil))
                ((symbol-function 'process-command) (lambda (_) '("ccls"))))
        (should (hash-table-p (eglot-initialization-options 'srv)))))))

(ert-deftest eglot-trx-test-clangd-client-capabilities ()
  (eglot-trx-test--with-config '((c++-mode clangd/inactive-regions))
    (eglot-trx-mode 1)
    (cl-letf (((symbol-function 'eglot--major-modes) (lambda (_) '(c++-mode)))
              ((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
              ((symbol-function 'process-command) (lambda (_) '("clangd"))))
      (eglot-trx-test--with-fake-server srv
        (let ((td (plist-get (eglot-client-capabilities srv) :textDocument)))
          (should (equal (plist-get td :inactiveRegionsCapabilities)
                         '(:inactiveRegions t)))
          ;; Eglot's own are kept.
          (should (plist-get td :hover)))
        (cl-letf (((symbol-function 'process-command)
                   (lambda (_) '("ccls"))))
          (should-not (plist-get (plist-get (eglot-client-capabilities srv)
                                            :textDocument)
                                 :inactiveRegionsCapabilities)))))))

(ert-deftest eglot-trx-test-clangd-semtok-setup ()
  (let ((eglot-semantic-token-types '("class"))
        (eglot-semantic-token-modifiers '("readonly"))
        (eglot-trx--semtok-names nil)
        (ext (eglot-trx--extension 'clangd/semantic-tokens)))
    (funcall (eglot-trx-extension-setup ext))
    (should (equal eglot-semantic-token-types
                   '("class" "concept" "label" "unknown")))
    (should (member "usedAsMutableReference" eglot-semantic-token-modifiers))
    (should (eq (get 'eglot-semantic-concept 'face-alias)
                'eglot-trx-clangd-concept))
    (funcall (eglot-trx-extension-teardown ext))
    (should (equal eglot-semantic-token-types '("class")))
    (should (equal eglot-semantic-token-modifiers '("readonly")))))

(defmacro eglot-trx-test--clangd-buffer (text &rest body)
  "Run BODY in a temporary buffer holding TEXT, as clangd's buffer.
Notifications for any URI find it, and its extensions are active."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (insert ,text)
     (let ((buf (current-buffer)))
       (cl-letf (((symbol-function 'eglot--find-buffer-visiting)
                  (lambda (_server _path) buf))
                 ((symbol-function 'eglot-trx-active-p) (lambda (_) t)))
         ,@body))))

(defun eglot-trx-test--range (l1 c1 l2 c2)
  "Return an LSP Range from line L1, column C1 to line L2, column C2."
  `(:start (:line ,l1 :character ,c1) :end (:line ,l2 :character ,c2)))

(ert-deftest eglot-trx-test-clangd-inactive-regions ()
  (eglot-trx-test--clangd-buffer "int a;\n#if 0\nint b;\n#endif\nint c;\n"
    (setq-local eglot--docver 3)
    (eglot-handle-notification
     'srv 'textDocument/inactiveRegions
     :textDocument '(:uri "file:///x.c" :version 3)
     :regions (vector (eglot-trx-test--range 2 0 2 6)))
    ;; The whole line, with its newline.
    (should (equal (mapcar (lambda (o) (cons (overlay-start o) (overlay-end o)))
                           eglot-trx-clangd--inactive-overlays)
                   '((14 . 21))))
    (should (equal (buffer-substring 14 21) "int b;\n"))
    ;; Regions of another version are ignored.
    (eglot-handle-notification
     'srv 'textDocument/inactiveRegions
     :textDocument '(:uri "file:///x.c" :version 2) :regions [])
    (should (= 1 (length eglot-trx-clangd--inactive-overlays)))
    ;; Without a version, they are taken.
    (eglot-handle-notification
     'srv 'textDocument/inactiveRegions
     :textDocument '(:uri "file:///x.c") :regions [])
    (should-not eglot-trx-clangd--inactive-overlays)
    (should-not (overlays-in (point-min) (point-max)))
    ;; Disabling removes them; enabling shows the last ones again.
    (setq eglot-trx-clangd--inactive-regions
          (list (eglot-trx-test--range 4 0 4 6)))
    (eglot-trx-clangd--show-inactive)
    (should (= 1 (length (overlays-in (point-min) (point-max)))))
    (eglot-trx-clangd--remove-inactive)
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest eglot-trx-test-clangd-file-status ()
  (should (equal (eglot-trx-clangd--status-string nil) ""))
  (should (equal (eglot-trx-clangd--status-string "idle") ""))
  (let ((s (eglot-trx-clangd--status-string
            "parsing includes, running Update")))
    (should (equal (substring-no-properties s) "clangd:parsing includes"))
    (should (equal (get-text-property 0 'help-echo s)
                   "clangd: parsing includes, running Update")))
  (eglot-trx-test--clangd-buffer ""
    (eglot-handle-notification 'srv 'textDocument/clangd.fileStatus
                               :uri "file:///x.c" :state "building AST")
    (should (equal eglot-trx-clangd--file-status "building AST"))
    (let ((eglot-mode-line-format '(eglot-mode-line-session)))
      (eglot-trx-clangd--status-enable)
      (eglot-trx-clangd--status-enable)
      (should (equal eglot-mode-line-format
                     '(eglot-mode-line-session eglot-trx-clangd-mode-line)))
      ;; `format-mode-line' gives "" in --batch, so call what it would.
      (should (equal (eglot-trx-clangd--mode-line) "clangd:building AST"))
      (eglot-trx-clangd--status-disable)
      (should (equal eglot-mode-line-format '(eglot-mode-line-session)))
      (should-not eglot-trx-clangd--file-status))))

(ert-deftest eglot-trx-test-clangd-qualified-name ()
  (should (equal (eglot-trx-clangd-qualified-name
                  '(:name "push_back" :containerName "std::vector::"))
                 "std::vector::push_back"))
  (should (equal (eglot-trx-clangd-qualified-name
                  '(:name "printf" :containerName nil))
                 "printf"))
  (should (equal (eglot-trx-clangd-qualified-name
                  '(:name "main" :containerName ""))
                 "main"))
  (should-not (eglot-trx-clangd-qualified-name '(:containerName "std::"))))

(ert-deftest eglot-trx-test-clangd-ast ()
  (let ((source (generate-new-buffer " *src*")))
    (unwind-protect
        (with-temp-buffer
          (with-current-buffer source (insert "  v.push_back(1);\n"))
          (eglot-trx-clangd--insert-ast
           ;; As sent by clangd 23.
           `(:role "expression" :kind "Member" :detail "push_back"
             :range ,(eglot-trx-test--range 0 2 0 13)
             :children [(:role "expression" :kind "DeclRef" :detail "v"
                         :range ,(eglot-trx-test--range 0 2 0 3))
                        (:role "type" :kind "Builtin")])
           source 0)
          (should (equal (buffer-string)
                         "Member push_back (expression)
  DeclRef v (expression)
  Builtin (type)\n"))
          (goto-char (point-min))
          (forward-line 1)
          (let ((b (button-at (+ 2 (point)))))
            (should (eq (button-get b 'source) source))
            (should (= 3 (button-get b 'beg)))
            (should (= 4 (button-get b 'end))))
          ;; Without a range, no button.
          (forward-line 1)
          (should-not (button-at (+ 2 (point)))))
      (kill-buffer source))))

(ert-deftest eglot-trx-test-clangd-memory ()
  (with-temp-buffer
    (let ((eglot-trx-clangd-memory-threshold 1000))
      (eglot-trx-clangd--insert-memory
       "clangd"
       '(:_self 0 :_total 6100
         :clangd_server (:_self 100 :_total 6000
                         :dynamic_index (:_self 4000 :_total 4000)
                         :tuscheduler (:_self 1900 :_total 1900)
                         :a (:_self 50 :_total 50))
         :file:///tmp/x.cpp (:_self 60 :_total 60)
         :other (:_self 40 :_total 40))
       0))
    ;; Sizes are in units of 1024 bytes; grouped entries are indented
    ;; like their siblings.
    (should (equal (buffer-string)
                   "       6k  clangd
     5.9k    clangd_server
     3.9k      dynamic_index
     1.9k      tuscheduler
       50      1 smaller entry
      100    2 smaller entries\n"))))

(provide 'eglot-trx-test)
;;; eglot-trx-test.el ends here
