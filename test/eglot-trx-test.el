;;; eglot-trx-test.el --- Unit tests for eglot-trx  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests that need no language server.  Server objects are stood in for
;; by symbols, with the few Eglot accessors used mocked out.

;;; Code:

(require 'ert)
(require 'eglot-trx)
(require 'eglot-trx-ty)
(require 'python)  ; For the derived-mode relationships of python-ts-mode.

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
                          diagnostic-docs ty/semantic-tokens ty/debug-info
                          ty/workspace-diagnostics))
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

;;;; Initialization options

(ert-deftest eglot-trx-test-merge-init-options ()
  (should (equal (eglot-trx--merge-init-options (make-hash-table) '(:a 1))
                 '(:a 1)))
  (should (equal (eglot-trx--merge-init-options '(:a 0 :b 2) '(:a 1 :c 3))
                 '(:a 0 :b 2 :c 3)))
  (should (equal (eglot-trx--merge-init-options '(:a 0) nil) '(:a 0)))
  (let ((h (make-hash-table)))
    (puthash "x" 1 h)
    (should (eq (eglot-trx--merge-init-options h '(:a 1)) h))))

(ert-deftest eglot-trx-test-server-command-p ()
  (cl-letf (((symbol-function 'jsonrpc--process) (lambda (_) 'proc))
            ((symbol-function 'process-command)
             (lambda (_) '("/usr/bin/uvx" "ty" "server"))))
    (should (eglot-trx-server-command-p 'srv "ty"))
    (should (eglot-trx-server-command-p 'srv "uvx"))
    (should-not (eglot-trx-server-command-p 'srv "pyright"))))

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
    (cl-letf (((symbol-function 'eglot--find-buffer-visiting)
               (lambda (_ path) (equal path "/p/open.py"))))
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

;;;; ty

(ert-deftest eglot-trx-test-ty-semtok-setup ()
  (let ((eglot-semantic-token-types '("class"))
        (eglot-semantic-token-modifiers '("readonly"))
        (eglot-trx-ty--added nil))
    (eglot-trx-ty--semtok-setup)
    (should (member "selfParameter" eglot-semantic-token-types))
    (should (member "escapeSequence" eglot-semantic-token-modifiers))
    (should (eq (get 'eglot-semantic-selfParameter 'face-alias)
                'eglot-trx-ty-self-parameter))
    (should (facep 'eglot-semantic-selfParameter))
    (eglot-trx-ty--semtok-teardown)
    (should (equal eglot-semantic-token-types '("class")))
    (should (equal eglot-semantic-token-modifiers '("readonly")))))

(provide 'eglot-trx-test)
;;; eglot-trx-test.el ends here
