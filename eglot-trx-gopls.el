;;; eglot-trx-gopls.el --- eglot-trx extensions for gopls  -*- lexical-binding: t; -*-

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

;; Extensions specific to gopls (https://go.dev/gopls), the Go
;; language server.  This file is loaded automatically when a
;; `gopls/...' extension is enabled.
;;
;; `gopls/semantic-tokens' turns on gopls's semantic tokens (off by
;; default) and teaches Eglot its non-standard ones: labels, format
;; directives such as %d, and modifiers giving the kind of a
;; variable's type (pointer, slice, map...).
;;
;; `gopls/inlay-hints' turns on the inlay hints chosen in
;; `eglot-trx-gopls-inlay-hints'; all are off by default.
;;
;; `gopls/code-lens' turns on the lenses chosen in
;; `eglot-trx-gopls-code-lenses' ("run test" is off by default), and
;; runs the tests of "run test" lenses with `compile'.
;;
;; `gopls/tests' runs the test, benchmark, fuzz test or example at
;; point, or the package's tests, with `compile'.
;;
;; `gopls/document-links' makes the links gopls finds (import paths,
;; URLs in comments) clickable.
;;
;; `gopls/new-files' has gopls fill new, empty Go files with their
;; package clause (and the copyright header of the package's files).
;;
;; `gopls/dialogs' lets gopls ask for the input of the refactorings
;; that need some: implement an interface, move a declaration to
;; another file, choose the struct tags to add or remove.
;;
;; `gopls/commands' adds an import, runs go get, go mod tidy, go
;; generate and govulncheck, and toggles compiler optimization details.
;;
;; `gopls/debug' shows gopls's views, statistics and debug server.
;;
;; `gopls/ignores' adds the directories eglot-trx-ignores ignores (see
;; docs/IgnoreFiles.org) to directoryFilters.
;;
;; The commands are in `eglot-trx-gopls-command-map'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'compile)
(require 'eglot)
(require 'jsonrpc)
(require 'eglot-trx)
(require 'eglot-trx-ignores-eglot)

(defgroup eglot-trx-gopls nil
  "Extensions of eglot-trx for gopls."
  :group 'eglot-trx
  :prefix "eglot-trx-gopls-")

(defconst eglot-trx-gopls--server-names '("gopls")
  "The names gopls reports in its serverInfo.")

(defun eglot-trx-gopls--server-p (server)
  "Non-nil if SERVER is gopls.
Before initialization, judge by its command line."
  (or (member (eglot-trx-server-name server) eglot-trx-gopls--server-names)
      (eglot-trx-server-command-p server "gopls")))

(defun eglot-trx-gopls--live-servers ()
  "Return the running gopls servers."
  (cl-loop for servers being the hash-values of eglot--servers-by-project
           append (cl-remove-if-not
                   (lambda (s) (and (jsonrpc-running-p s)
                                    (eglot-trx-gopls--server-p s)))
                   servers)))

(defun eglot-trx-gopls--set-and-signal (symbol value)
  "Set SYMBOL to VALUE and send the configuration to running servers.
For options that are part of the workspace configuration."
  (set-default-toplevel-value symbol value)
  (dolist (server (eglot-trx-gopls--live-servers))
    (ignore-errors (eglot-signal-didChangeConfiguration server))))

(defun eglot-trx-gopls--bool (value)
  "Return t if VALUE is non-nil, else :json-false."
  (if value t :json-false))

(defun eglot-trx-gopls--command-params (command args)
  "Return ExecuteCommandParams running gopls COMMAND with ARGS, a list."
  `(:command ,command :arguments ,(vconcat args)))

(defun eglot-trx-gopls--execute (command &rest args)
  "Run gopls COMMAND with ARGS on the current server; return the result."
  (eglot--request (eglot--current-server-or-lose) :workspace/executeCommand
                  (eglot-trx-gopls--command-params command args)))

(defun eglot-trx-gopls--execute-async (command args done &optional server)
  "Run gopls COMMAND with ARGS, a list, without waiting.
Call DONE with the result when gopls is done; report errors.  The
command goes to SERVER, by default the current buffer's server."
  (jsonrpc-async-request
   (or server (eglot--current-server-or-lose)) :workspace/executeCommand
   (eglot-trx-gopls--command-params command args)
   :success-fn done
   :error-fn (lambda (err)
               (message "gopls: %s failed: %s" command
                        (or (plist-get err :message) err)))
   :timeout-fn (lambda () (message "gopls: %s timed out" command))
   :timeout 600))

(defun eglot-trx-gopls--buffer-uri ()
  "Return the URI of the current buffer's file."
  (eglot-path-to-uri (or buffer-file-name
                         (user-error "Buffer is not visiting a file"))))

(defun eglot-trx-gopls--go-mod ()
  "Return the go.mod file of the current buffer's module."
  (if-let* ((dir (locate-dominating-file (or buffer-file-name
                                             default-directory)
                                         "go.mod")))
      (expand-file-name "go.mod" dir)
    (user-error "No go.mod file found")))

(defun eglot-trx-gopls--show (name insert)
  "Show a buffer called NAME in `special-mode' filled by calling INSERT."
  (let ((buf (get-buffer-create name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (special-mode)
        (funcall insert)
        (goto-char (point-min))))
    (display-buffer buf)
    buf))

;;;; gopls/semantic-tokens

(defface eglot-trx-gopls-label
  '((t (:inherit font-lock-constant-face)))
  "Face for labels of break, continue and goto (gopls semantic tokens)."
  :group 'eglot-trx-gopls)

(defface eglot-trx-gopls-format
  '((t (:inherit font-lock-escape-face)))
  "Face added to format directives such as %d in format strings.
From gopls semantic tokens."
  :group 'eglot-trx-gopls)

(defface eglot-trx-gopls-shadowing
  '((t nil))
  "Face added to definitions shadowing a variable of an outer scope.
From gopls semantic tokens.  Empty by default."
  :group 'eglot-trx-gopls)

(defface eglot-trx-gopls-pointer
  '((t nil))
  "Face added to names of pointer type (gopls semantic tokens).
Empty by default."
  :group 'eglot-trx-gopls)

(defface eglot-trx-gopls-array
  '((t nil))
  "Face added to names of array type (gopls semantic tokens).
Empty by default."
  :group 'eglot-trx-gopls)

(defface eglot-trx-gopls-slice
  '((t nil))
  "Face added to names of slice type (gopls semantic tokens).
Empty by default."
  :group 'eglot-trx-gopls)

(defface eglot-trx-gopls-map
  '((t nil))
  "Face added to names of map type (gopls semantic tokens).
Empty by default."
  :group 'eglot-trx-gopls)

(defface eglot-trx-gopls-chan
  '((t nil))
  "Face added to names of channel type (gopls semantic tokens).
Empty by default."
  :group 'eglot-trx-gopls)

(defface eglot-trx-gopls-signature
  '((t nil))
  "Face added to names of function type (gopls semantic tokens).
Empty by default."
  :group 'eglot-trx-gopls)

(defface eglot-trx-gopls-bool
  '((t nil))
  "Face added to names of boolean type (gopls semantic tokens).
Empty by default."
  :group 'eglot-trx-gopls)

(defconst eglot-trx-gopls--token-types
  '(("label" . eglot-trx-gopls-label))
  "Semantic token types of gopls unknown to Eglot, with their faces.")

(defconst eglot-trx-gopls--token-modifiers
  '(("format" . eglot-trx-gopls-format)
    ("shadowing" . eglot-trx-gopls-shadowing)
    ("pointer" . eglot-trx-gopls-pointer)
    ("array" . eglot-trx-gopls-array)
    ("slice" . eglot-trx-gopls-slice)
    ("map" . eglot-trx-gopls-map)
    ("chan" . eglot-trx-gopls-chan)
    ("signature" . eglot-trx-gopls-signature)
    ("bool" . eglot-trx-gopls-bool))
  "Semantic token modifiers of gopls unknown to Eglot, with their faces.
gopls only sends the modifiers the client asks for.  Not included are
its \"string\", \"number\", \"interface\" and \"struct\" modifiers:
Eglot names its faces after tokens, and its faces of these names, for
the token types, would paint, say, every variable of string type like
a string literal.")

(eglot-trx-define-extension gopls/semantic-tokens
  "Turn on gopls's semantic tokens; fontify labels, format directives..."
  :servers eglot-trx-gopls--server-names
  :init-options
  (lambda (server)
    (when (eglot-trx-gopls--server-p server)
      '(:semanticTokens t)))
  :setup (lambda ()
           (eglot-trx-add-semtok 'gopls/semantic-tokens
                                 eglot-trx-gopls--token-types
                                 eglot-trx-gopls--token-modifiers))
  :teardown (lambda () (eglot-trx-remove-semtok 'gopls/semantic-tokens))
  :enable #'eglot-trx-semtok-refontify)

;;;; gopls/inlay-hints

(defconst eglot-trx-gopls--hint-names
  '((assign-variable-types . :assignVariableTypes)
    (composite-literal-fields . :compositeLiteralFields)
    (composite-literal-types . :compositeLiteralTypes)
    (constant-values . :constantValues)
    (function-type-parameters . :functionTypeParameters)
    (ignored-error . :ignoredError)
    (parameter-names . :parameterNames)
    (range-variable-types . :rangeVariableTypes))
  "The inlay hints of gopls: option symbols and gopls's names.")

(defcustom eglot-trx-gopls-inlay-hints
  '(parameter-names function-type-parameters constant-values)
  "Which inlay hints gopls offers.
A list of:
  `parameter-names'           names of parameters, at arguments
  `function-type-parameters'  type arguments of generic calls
  `constant-values'           values of constants
  `assign-variable-types'     types of variables in := and var x = ...
  `range-variable-types'      types of the variables of range clauses
  `composite-literal-fields'  field names in struct literals
  `composite-literal-types'   element types in composite literals
  `ignored-error'             \"// ignore error\" after calls whose
                              error result is discarded
Used with the `gopls/inlay-hints' extension; Eglot shows the hints
with `eglot-inlay-hints-mode'.  Setting this with Customize or
`setopt' updates running servers."
  :type `(set ,@(mapcar (lambda (h) `(const ,(car h)))
                        eglot-trx-gopls--hint-names))
  :set #'eglot-trx-gopls--set-and-signal
  :group 'eglot-trx-gopls)

(defun eglot-trx-gopls--inlay-hints-configuration (_server)
  "Return the workspace configuration enabling gopls's inlay hints."
  `(:gopls
    (:hints
     ,(cl-loop for (name . key) in eglot-trx-gopls--hint-names
               append (list key (eglot-trx-gopls--bool
                                 (memq name eglot-trx-gopls-inlay-hints)))))))

(eglot-trx-define-extension gopls/inlay-hints
  "Turn on gopls's inlay hints (see `eglot-trx-gopls-inlay-hints')."
  :servers eglot-trx-gopls--server-names
  :capability '(:inlayHintProvider)
  :workspace-configuration #'eglot-trx-gopls--inlay-hints-configuration)

;;;; Running tests

(defcustom eglot-trx-gopls-go-program "go"
  "The go command, used to run tests."
  :type 'string
  :group 'eglot-trx-gopls)

(defcustom eglot-trx-gopls-test-flags nil
  "Extra arguments of \"go test\", such as (\"-v\" \"-count=1\").
Used by the `gopls/tests' commands and the \"run test\" lenses."
  :type '(repeat string)
  :group 'eglot-trx-gopls)

(defconst eglot-trx-gopls--test-name-regexp
  "\\`\\(Test\\|Benchmark\\|Fuzz\\|Example\\)\\(?:[^[:lower:]]\\|\\'\\)"
  "Regexp matching the names of the functions \"go test\" runs.")

(defun eglot-trx-gopls--names-regexp (names)
  "Return a regexp for go test matching exactly NAMES."
  (concat "^(" (string-join names "|") ")$"))

(defun eglot-trx-gopls-test-command (names &optional flags)
  "Return the shell command running the tests NAMES of a package.
NAMES are the names of tests, benchmarks, fuzz tests and examples, or
nil for all of the package's tests.  FLAGS are extra arguments of go
test.  The command runs the package of the current directory."
  (let* ((benchmarks (cl-remove-if-not
                      (lambda (n) (string-prefix-p "Benchmark" n)) names))
         (others (cl-set-difference names benchmarks :test #'equal))
         (args (append (list eglot-trx-gopls-go-program "test")
                       flags
                       (cond (others
                              (list "-run" (eglot-trx-gopls--names-regexp
                                            others)))
                             (benchmarks (list "-run" "^$")))
                       (and benchmarks
                            (list "-bench" (eglot-trx-gopls--names-regexp
                                            benchmarks)))
                       (list "."))))
    (mapconcat #'shell-quote-argument args " ")))

(defvar eglot-trx-gopls--last-test nil
  "The (COMMAND . DIRECTORY) last run by the `gopls/tests' commands.")

(defun eglot-trx-gopls--compile (dir command)
  "Run COMMAND in directory DIR with `compile'."
  (setq eglot-trx-gopls--last-test (cons command dir))
  (let ((default-directory (file-name-as-directory dir)))
    (compilation-start command)))

(defun eglot-trx-gopls--run-tests (dir names)
  "Run the tests NAMES of the package in directory DIR with `compile'.
NAMES nil means all of them."
  (eglot-trx-gopls--compile
   dir (eglot-trx-gopls-test-command names eglot-trx-gopls-test-flags)))

(defun eglot-trx-gopls--test-functions ()
  "Return the test functions of this buffer, from gopls's document symbols.
A list of (NAME BEG . END)."
  (let ((symbols (eglot--request (eglot--current-server-or-lose)
                                 :textDocument/documentSymbol
                                 `(:textDocument
                                   ,(eglot--TextDocumentIdentifier)))))
    (save-excursion
      (save-restriction
        (widen)
        (cl-loop with case-fold-search = nil
                 with starts = (eglot-trx-line-starts)
                 for s across symbols
                 for name = (plist-get s :name)
                 for range = (or (plist-get s :range)
                                 (plist-get (plist-get s :location) :range))
                 when (and (stringp name) range
                           ;; 12 is Function: methods are no tests.
                           (eql (plist-get s :kind) 12)
                           (string-match-p eglot-trx-gopls--test-name-regexp
                                           name))
                 collect (cons name (eglot-trx-range-region starts range)))))))

(defun eglot-trx-gopls-test-at-point (&optional choose)
  "Run the test, benchmark, fuzz test or example at point with `compile'.
Outside of one, or with prefix argument CHOOSE, choose one of the
file's.  It runs with \"go test\" (see `eglot-trx-gopls-test-flags'),
so \\[recompile] in its buffer runs it again."
  (interactive "P")
  (eglot-trx-require-active 'gopls/tests)
  (let* ((tests (or (eglot-trx-gopls--test-functions)
                    (user-error "No tests in this file")))
         (here (cl-find-if (lambda (test)
                             (<= (cadr test) (point) (cddr test)))
                           tests))
         (name (if (and here (not choose))
                   (car here)
                 (completing-read (format-prompt "Run test" (car here))
                                  (mapcar #'car tests) nil t nil nil
                                  (car here)))))
    (eglot-trx-gopls--run-tests default-directory (list name))))

(defun eglot-trx-gopls-test-package ()
  "Run the tests of the current package with `compile'."
  (interactive)
  (eglot-trx-require-active 'gopls/tests)
  (eglot-trx-gopls--run-tests default-directory nil))

(defun eglot-trx-gopls-test-rerun ()
  "Run again what the `gopls/tests' commands or lenses last ran."
  (interactive)
  (pcase-let ((`(,command . ,dir) (or eglot-trx-gopls--last-test
                                      (user-error "No test has run yet"))))
    (eglot-trx-gopls--compile dir command)))

(eglot-trx-define-extension gopls/tests
  "Run the test at point, or the package's tests, with `compile'."
  :servers eglot-trx-gopls--server-names
  :capability '(:documentSymbolProvider))

;;;; gopls/code-lens

(defconst eglot-trx-gopls--code-lens-names
  '(generate regenerate_cgo run_govulncheck test tidy upgrade_dependency
             vendor vulncheck)
  "The code lenses of gopls.")

(defcustom eglot-trx-gopls-code-lenses '((test . t))
  "Which of gopls's code lenses to turn on or off.
An alist of (LENS . ENABLED).  The lenses of go.mod files (`tidy',
`upgrade_dependency', `vendor', `run_govulncheck'), of //go:generate
comments (`generate') and of cgo (`regenerate_cgo') are on by default;
`test' (\"run test\" and \"run benchmark\" above test functions) and
`vulncheck' are off.  Lenses not listed keep gopls's default.  Used
with the `gopls/code-lens' extension.  Setting this with Customize or
`setopt' updates running servers."
  :type `(alist :key-type (choice ,@(mapcar (lambda (n) `(const ,n))
                                            eglot-trx-gopls--code-lens-names))
                :value-type boolean)
  :set #'eglot-trx-gopls--set-and-signal
  :group 'eglot-trx-gopls)

(defcustom eglot-trx-gopls-run-tests-with-compile t
  "If non-nil, the \"run test\" lenses run \"go test\" with `compile'.
Otherwise gopls runs the tests, and reports their output in messages."
  :type 'boolean
  :group 'eglot-trx-gopls)

(defun eglot-trx-gopls--code-lens-configuration (_server)
  "Return the workspace configuration choosing gopls's code lenses."
  (when eglot-trx-gopls-code-lenses
    `(:gopls
      (:codelenses
       ,(cl-loop for (name . on) in eglot-trx-gopls-code-lenses
                 append (list (intern (format ":%s" name))
                              (eglot-trx-gopls--bool on)))))))

(defun eglot-trx-gopls--run-tests-command (server args)
  "Handle the gopls.run_tests command, with ARGS, for SERVER.
ARGS is a list whose first element has the :URI of the test file and
the names of its :Tests and :Benchmarks."
  (if (not eglot-trx-gopls-run-tests-with-compile)
      (progn
        (message "gopls: running tests...")
        (eglot-trx-gopls--execute-async
         "gopls.run_tests" args
         (lambda (_) (message "gopls: tests done"))
         server))
    (let ((arg (car args)))
      (eglot-trx-gopls--run-tests
       (file-name-directory (eglot-uri-to-path (plist-get arg :URI)))
       (append (plist-get arg :Tests) (plist-get arg :Benchmarks) nil)))))

(eglot-trx-define-extension gopls/code-lens
  "Choose gopls's lenses; run tests with `compile' (use with `code-lens')."
  :servers eglot-trx-gopls--server-names
  :capability '(:codeLensProvider)
  :workspace-configuration #'eglot-trx-gopls--code-lens-configuration
  :setup (lambda ()
           (eglot-trx-add-client-command "gopls.run_tests"
                                         #'eglot-trx-gopls--run-tests-command))
  :teardown (lambda () (eglot-trx-remove-client-command "gopls.run_tests")))

;;;; gopls/document-links

(defface eglot-trx-gopls-link
  '((t (:inherit link)))
  "Face for the links gopls finds: import paths, URLs in comments."
  :group 'eglot-trx-gopls)

(defvar-local eglot-trx-gopls--link-overlays nil
  "Overlays of the document links of this buffer.")

(defvar-local eglot-trx-gopls--links-inflight nil
  "Token of the latest document link request of this buffer.")

(defvar-keymap eglot-trx-gopls-link-map
  :doc "Keymap active on the document links gopls finds."
  "<mouse-2>" #'eglot-trx-gopls-follow-link-mouse)

(defun eglot-trx-gopls--clear-links ()
  "Remove the document link overlays of this buffer."
  (mapc #'delete-overlay eglot-trx-gopls--link-overlays)
  (setq eglot-trx-gopls--link-overlays nil))

(defun eglot-trx-gopls--apply-links (links)
  "Show LINKS, a vector of DocumentLinks, in this buffer."
  (eglot-trx-gopls--clear-links)
  (save-excursion
    (save-restriction
      (widen)
      (cl-loop
       with starts = (and (cl-plusp (length links)) (eglot-trx-line-starts))
       for link across links
       for (beg . end) = (eglot-trx-range-region starts (plist-get link :range))
       for target = (plist-get link :target)
       when (< beg end)
       do (let ((ov (make-overlay beg end nil t nil)))
            (overlay-put ov 'eglot-trx-gopls-link link)
            (overlay-put ov 'face 'eglot-trx-gopls-link)
            (overlay-put ov 'mouse-face 'highlight)
            (overlay-put ov 'follow-link t)
            (overlay-put ov 'keymap eglot-trx-gopls-link-map)
            (overlay-put ov 'help-echo
                         (concat (or (plist-get link :tooltip) target "link")
                                 "\nmouse-2: visit"))
            (overlay-put ov 'evaporate t)
            (push ov eglot-trx-gopls--link-overlays))))))

(defun eglot-trx-gopls--request-links ()
  "Request the document links of this buffer from its server."
  (when-let* ((server (eglot-current-server)))
    (eglot--signal-textDocument/didChange)
    (let ((buffer (current-buffer))
          (tick (buffer-chars-modified-tick))
          (token (make-symbol "request")))
      (setq eglot-trx-gopls--links-inflight token)
      (jsonrpc-async-request
       server :textDocument/documentLink
       `(:textDocument ,(eglot--TextDocumentIdentifier))
       :success-fn
       (lambda (links)
         (when (and (buffer-live-p buffer)
                    (eq token (buffer-local-value
                               'eglot-trx-gopls--links-inflight buffer)))
           (with-current-buffer buffer
             (when (and (eglot-trx-active-p 'gopls/document-links)
                        (= tick (buffer-chars-modified-tick)))
               (with-demoted-errors "eglot-trx gopls links: %S"
                 (eglot-trx-gopls--apply-links (or links [])))))))
       :error-fn #'ignore
       :timeout-fn #'ignore))))

(defun eglot-trx-gopls--links-on-change ()
  "Request new links after Eglot sent changes to the server."
  (when (eglot-trx-active-p 'gopls/document-links)
    (eglot-trx-gopls--request-links)))

(defun eglot-trx-gopls--link-at (pos)
  "Return the DocumentLink at POS, or nil."
  (cl-some (lambda (ov) (overlay-get ov 'eglot-trx-gopls-link))
           (overlays-at pos)))

(defun eglot-trx-gopls--visit-target (target)
  "Visit the document link TARGET, a URI."
  (if (string-prefix-p "file:" target)
      (let ((line (and (string-match "#L\\([0-9]+\\)\\'" target)
                       (string-to-number (match-string 1 target)))))
        (find-file (eglot-uri-to-path (replace-regexp-in-string
                                       "#.*\\'" "" target)))
        (when line
          (goto-char (point-min))
          (forward-line (1- line))))
    (browse-url target)))

(defun eglot-trx-gopls-follow-link (&optional pos)
  "Visit the target of the link gopls found at POS, or at point."
  (interactive)
  (eglot-trx-require-active 'gopls/document-links)
  (let* ((link (or (eglot-trx-gopls--link-at (or pos (point)))
                   (user-error "No link here")))
         (target (or (plist-get link :target)
                     (and (eglot-server-capable :documentLinkProvider
                                                :resolveProvider)
                          (plist-get (eglot--request
                                      (eglot--current-server-or-lose)
                                      :documentLink/resolve link)
                                     :target))
                     (user-error "This link has no target"))))
    (eglot-trx-gopls--visit-target target)))

(defun eglot-trx-gopls-follow-link-mouse (event)
  "Visit the target of the link clicked on in EVENT."
  (interactive "e")
  (let ((posn (event-start event)))
    (with-selected-window (posn-window posn)
      (eglot-trx-gopls-follow-link (posn-point posn)))))

(defun eglot-trx-gopls--links-enable ()
  "Show gopls's document links in this buffer."
  (add-hook 'eglot--send-changes-hook #'eglot-trx-gopls--links-on-change nil t)
  (eglot-trx-gopls--request-links))

(defun eglot-trx-gopls--links-disable ()
  "Stop showing document links in this buffer."
  (remove-hook 'eglot--send-changes-hook #'eglot-trx-gopls--links-on-change t)
  (setq eglot-trx-gopls--links-inflight nil)
  (eglot-trx-gopls--clear-links))

(eglot-trx-define-extension gopls/document-links
  "Make the links gopls finds (import paths, URLs in comments) clickable."
  :servers eglot-trx-gopls--server-names
  :capability '(:documentLinkProvider)
  :enable #'eglot-trx-gopls--links-enable
  :disable #'eglot-trx-gopls--links-disable)

;;;; gopls/new-files

(defun eglot-trx-gopls--new-file-p ()
  "Non-nil if this buffer is a new Go file: empty, and empty on disk."
  (and buffer-file-name
       (string-suffix-p ".go" buffer-file-name)
       (zerop (buffer-size))
       (let ((attrs (file-attributes buffer-file-name)))
         (or (null attrs) (zerop (file-attribute-size attrs))))))

(defun eglot-trx-gopls--new-file-enable ()
  "Tell gopls this buffer's file is new, if it is.
gopls answers by inserting the package clause, and the copyright
header of the package's other files."
  (when (eglot-trx-gopls--new-file-p)
    (jsonrpc-notify (eglot--current-server-or-lose) :workspace/didCreateFiles
                    `(:files [(:uri ,(eglot-trx-gopls--buffer-uri))]))))

(eglot-trx-define-extension gopls/new-files
  "Have gopls insert the package clause in new Go files."
  :servers eglot-trx-gopls--server-names
  :capability '(:workspace :fileOperations :didCreate)
  :enable #'eglot-trx-gopls--new-file-enable)

;;;; gopls/dialogs

;; gopls's interactive resolution (golang/go#76331): before running
;; some commands, the client calls command/resolve, which answers with
;; a form, questions to ask the user (formFields).  The client calls it
;; again with the answers (formAnswers) until no question remains, the
;; answers being valid, then runs the command with the answers.
;; Without client support, gopls offers neither "Implement interface"
;; nor "Move declaration", and uses default tags for struct tags.

(defconst eglot-trx-gopls--dialog-commands
  '("gopls.implement_interface" "gopls.move_declaration" "gopls.modify_tags"
    "gopls.dragon_slayer")
  "The gopls commands that may ask questions, run by `gopls/dialogs'.")

(defconst eglot-trx-gopls--input-types
  ["string" "bool" "number" "enum" "lazyEnum" "file" "list"]
  "The kinds of form fields `gopls/dialogs' can ask for.")

(defun eglot-trx-gopls--field-prompt (field default)
  "Return the minibuffer prompt for the form FIELD with DEFAULT.
DEFAULT is shown as the default if it is a non-empty string."
  (let* ((desc (or (plist-get field :description) (plist-get field :id)))
         (desc (if (string-empty-p desc) desc
                 (concat (upcase (substring desc 0 1)) (substring desc 1))))
         (err (plist-get field :error)))
    (format-prompt (if (and (stringp err) (not (string-empty-p err)))
                       (format "%s [%s]" desc err)
                     desc)
                   (and (stringp default) (not (string-empty-p default))
                        default))))

(defun eglot-trx-gopls--enum-table (server type)
  "Return a completion table of the entries of the lazy enum TYPE.
SERVER finds them with interactive/listEnum, from what is typed: the
table is in Eglot's completion category, so its entries are taken as
the server gives them.  Typing while waiting for the server stops
waiting, and the entries are asked for again for the next string."
  (let ((cache (make-hash-table :test #'equal)))
    (lambda (string pred action)
      (if (eq action 'metadata)
          '(metadata (category . eglot-capf))
        (let ((entries
               (let ((known (gethash string cache 'unknown)))
                 (if (not (eq known 'unknown))
                     known
                   (let ((result
                          (ignore-errors
                            (eglot--request
                             server :interactive/listEnum
                             `(:source ,(plist-get type :source)
                               ,@(and (plist-get type :config)
                                      `(:config ,(plist-get type :config)))
                               :query ,string)
                             :cancel-on-input t
                             :cancel-on-input-retval
                             'eglot-trx-gopls--canceled))))
                     ;; Not remembered if canceled.
                     (if (eq result 'eglot-trx-gopls--canceled)
                         nil
                       (puthash string (append result nil) cache)))))))
          ;; The server already filtered them for STRING.
          (complete-with-action
           action
           (mapcar (lambda (e)
                     (propertize (plist-get e :value)
                                 'eglot-trx-gopls-description
                                 (plist-get e :description)))
                   entries)
           (if (eq action t) "" string) pred))))))

(defun eglot-trx-gopls--enum-annotation (candidate)
  "Annotate the enum entry CANDIDATE with its description."
  (when-let* ((desc (get-text-property 0 'eglot-trx-gopls-description
                                       candidate)))
    (unless (equal desc candidate)
      (concat "  " (propertize desc 'face 'completions-annotations)))))

(defun eglot-trx-gopls--read-enum (prompt entries default)
  "Read one of ENTRIES, EnumEntry plists, with PROMPT; return its value.
DEFAULT is the value of the default entry, or nil."
  (let* ((choices (mapcar (lambda (e)
                            (cons (or (plist-get e :description)
                                      (plist-get e :value))
                                  (plist-get e :value)))
                          entries))
         (default (car (rassoc default choices)))
         (choice (completing-read (format-prompt prompt default)
                                  choices nil t nil nil default)))
    (cdr (assoc choice choices))))

(defun eglot-trx-gopls--file-predicate (type)
  "Return a predicate for `read-file-name' from the file field TYPE."
  (let ((filters (append (plist-get type :filters) nil)))
    (lambda (file)
      (or (null filters)
          (file-directory-p file)
          (member (file-name-extension file) filters)))))

(defun eglot-trx-gopls--read-value (server type prompt default)
  "Read an answer of field TYPE with PROMPT; return its JSON value.
DEFAULT is the server's default answer, or nil.  SERVER answers the
queries of lazy enums."
  (let ((default-string (and default (format "%s" default))))
    (pcase (plist-get type :kind)
      ("bool" (if (y-or-n-p (string-remove-suffix ": " prompt)) t :json-false))
      ("number" (read-number prompt (and (numberp default) default)))
      ("enum" (eglot-trx-gopls--read-enum
               (string-remove-suffix ": " prompt)
               (append (plist-get type :entries) nil) default))
      ("lazyEnum"
       (let ((completion-extra-properties
              '(:annotation-function eglot-trx-gopls--enum-annotation)))
         (completing-read prompt (eglot-trx-gopls--enum-table server type)
                          nil nil nil nil default-string)))
      ("file"
       (let* ((existence (or (plist-get type :existence) 0))
              ;; Only existing files (bit 2) and not new ones (bit 1).
              (must-exist (and (= (logand existence 3) 2) t))
              (file (read-file-name
                     prompt nil
                     (and default-string (eglot-uri-to-path default-string))
                     must-exist nil (eglot-trx-gopls--file-predicate type))))
         (eglot-path-to-uri (expand-file-name file))))
      ("list"
       (let ((element (plist-get type :elementType)))
         (vconcat
          (if (equal (plist-get element :kind) "enum")
              (let ((entries (append (plist-get element :entries) nil)))
                (mapcar (lambda (choice)
                          (or (plist-get (cl-find choice entries
                                                  :key (lambda (e)
                                                         (plist-get e :value))
                                                  :test #'equal)
                                         :value)
                              choice))
                        (completing-read-multiple
                         prompt (mapcar (lambda (e) (plist-get e :value))
                                        entries))))
            (mapcar (lambda (s)
                      (if (equal (plist-get element :kind) "number")
                          (string-to-number s)
                        s))
                    (split-string (read-string prompt nil nil
                                               (and (vectorp default)
                                                    (mapconcat
                                                     (lambda (x) (format "%s" x))
                                                     default ",")))
                                  "," t "[ \t]+"))))))
      (_ (read-string prompt nil nil default-string)))))

(defun eglot-trx-gopls--ask-form (server fields answers)
  "Ask the questions of the form FIELDS; return the answers, a vector.
ANSWERS are the previous answers, FormAnswer plists, whose values are
the defaults.  SERVER answers the queries of lazy enums."
  (vconcat
   (cl-loop
    for field across fields
    for id = (plist-get field :id)
    for previous = (cl-find id answers :key (lambda (a) (plist-get a :id))
                            :test #'equal)
    for default = (if previous (plist-get previous :value)
                    (plist-get field :default))
    for type = (or (plist-get field :type) '(:kind "string"))
    for value = (eglot-trx-gopls--read-value
                 server type
                 (eglot-trx-gopls--field-prompt
                  field (and (member (plist-get type :kind)
                                     '("string" "lazyEnum" "file"))
                             (stringp default) default))
                 default)
    unless (and (not (eq (plist-get field :required) t))
                (equal value ""))
    collect `(:id ,id :value ,value))))

(defun eglot-trx-gopls--resolve-command (server params)
  "Ask the questions SERVER has before running the command PARAMS.
PARAMS is an ExecuteCommandParams.  Return it with the answers."
  (let ((answers nil))
    (cl-loop
     (let* ((result (eglot--request
                     server :command/resolve
                     (if answers `(,@params :formAnswers ,answers) params)))
            (fields (plist-get result :formFields)))
       (when (seq-empty-p fields)
         (cl-return (cl-loop for (k v) on result by #'cddr
                             unless (eq k :formFields)
                             append (list k v))))
       (setq answers (eglot-trx-gopls--ask-form
                      server fields
                      (append (or (plist-get result :formAnswers) answers)
                              nil)))))))

(defun eglot-trx-gopls--dialog-command (command)
  "Return a client command handler running COMMAND after its dialog."
  (lambda (server args)
    (let ((params (eglot-trx-gopls--command-params command args)))
      (eglot--request
       server :workspace/executeCommand
       (if (and (eglot-trx-server-capable server :experimental
                                          :interactiveResolveProvider)
                (eglot-trx-enabled-for-server-p 'gopls/dialogs server))
           (eglot-trx-gopls--resolve-command server params)
         params)))))

(eglot-trx-define-extension gopls/dialogs
  "Answer gopls's questions (implement interface, move declaration, tags)."
  :servers eglot-trx-gopls--server-names
  :client-capabilities
  (lambda (server)
    (when (eglot-trx-gopls--server-p server)
      `(:experimental
        (:interactiveResolve (:inputTypes ,eglot-trx-gopls--input-types)))))
  :setup (lambda ()
           (dolist (c eglot-trx-gopls--dialog-commands)
             (eglot-trx-add-client-command
              c (eglot-trx-gopls--dialog-command c))))
  :teardown (lambda ()
              (mapc #'eglot-trx-remove-client-command
                    eglot-trx-gopls--dialog-commands)))

;;;; gopls/commands

(defun eglot-trx-gopls--known-packages ()
  "Return the packages the current file can import, a list."
  (append (plist-get (eglot-trx-gopls--execute
                      "gopls.list_known_packages"
                      `(:URI ,(eglot-trx-gopls--buffer-uri)))
                     :Packages)
          nil))

(defun eglot-trx-gopls-add-import (package)
  "Import PACKAGE in the current file.
Interactively, choose among the packages the file can import."
  (interactive
   (progn (eglot-trx-require-active 'gopls/commands)
          (list (completing-read "Import package: "
                                 (eglot-trx-gopls--known-packages)))))
  (eglot-trx-require-active 'gopls/commands)
  (eglot-trx-gopls--execute "gopls.add_import"
                            `(:ImportPath ,package
                              :URI ,(eglot-trx-gopls--buffer-uri))))

(defun eglot-trx-gopls--string-at-point ()
  "Return the contents of the Go string literal at point, or nil."
  (let ((ppss (syntax-ppss)))
    (when (nth 3 ppss)
      (save-excursion
        (goto-char (nth 8 ppss))
        (ignore-errors
          (let ((beg (1+ (point))))
            (forward-sexp)
            (buffer-substring-no-properties beg (1- (point)))))))))

(defun eglot-trx-gopls-go-get (package)
  "Run \"go get\" for PACKAGE in the current module, adding it to go.mod.
Interactively, the default is the import path at point."
  (interactive
   (progn (eglot-trx-require-active 'gopls/commands)
          (let ((default (eglot-trx-gopls--string-at-point)))
            (list (read-string (format-prompt "go get package" default)
                               nil nil default)))))
  (eglot-trx-require-active 'gopls/commands)
  (when (string-empty-p package) (user-error "No package given"))
  (message "gopls: go get %s..." package)
  (eglot-trx-gopls--execute-async
   "gopls.go_get_package"
   (list `(:URI ,(eglot-trx-gopls--buffer-uri) :Pkg ,package :AddRequire t))
   (lambda (_) (message "gopls: go get %s done" package))))

(defun eglot-trx-gopls-mod-tidy ()
  "Run \"go mod tidy\" for the current module."
  (interactive)
  (eglot-trx-require-active 'gopls/commands)
  (let ((go-mod (eglot-trx-gopls--go-mod)))
    (eglot-trx-gopls--execute-async
     "gopls.tidy" (list `(:URIs [,(eglot-path-to-uri go-mod)]))
     (lambda (_) (message "gopls: go mod tidy done")))))

(defun eglot-trx-gopls-generate (&optional recursive)
  "Run \"go generate\" in the current package's directory.
With prefix argument RECURSIVE, also in the directories below it."
  (interactive "P")
  (eglot-trx-require-active 'gopls/commands)
  (eglot-trx-gopls--execute-async
   "gopls.generate"
   (list `(:Dir ,(eglot-path-to-uri (directory-file-name
                                     (expand-file-name default-directory)))
           :Recursive ,(eglot-trx-gopls--bool recursive)))
   (lambda (_) (message "gopls: go generate done"))))

(defun eglot-trx-gopls-vulncheck (&optional pattern)
  "Run govulncheck on the current module's packages.
PATTERN is the package pattern, \"./...\" by default; interactively,
with a prefix argument, read it.  The vulnerabilities found are
diagnostics of go.mod.  Files must be saved first."
  (interactive
   (list (and current-prefix-arg
              (read-string (format-prompt "Package pattern" "./...")
                           nil nil "./..."))))
  (eglot-trx-require-active 'gopls/commands)
  (let ((go-mod (eglot-trx-gopls--go-mod)))
    (message "gopls: running govulncheck...")
    (eglot-trx-gopls--execute-async
     "gopls.vulncheck"
     (list `(:URI ,(eglot-path-to-uri go-mod) :Pattern ,(or pattern "./...")))
     (lambda (_)
       (message "gopls: govulncheck done; see the diagnostics of %s"
                (abbreviate-file-name go-mod))))))

(defun eglot-trx-gopls-toggle-compiler-details ()
  "Show or hide the compiler's optimization decisions for this package.
They are diagnostics: escapes to the heap, inlining, bounds checks."
  (interactive)
  (eglot-trx-require-active 'gopls/commands)
  (eglot-trx-gopls--execute "gopls.gc_details" (eglot-trx-gopls--buffer-uri)))

(eglot-trx-define-extension gopls/commands
  "Add imports; go get, go mod tidy, go generate, govulncheck..."
  :servers eglot-trx-gopls--server-names
  :capability '(:executeCommandProvider))

;;;; gopls/debug

(defun eglot-trx-gopls--path (uri)
  "Return URI as an abbreviated file name."
  (if (stringp uri) (abbreviate-file-name (eglot-uri-to-path uri)) ""))

(defun eglot-trx-gopls-views ()
  "Show gopls's views: the builds (modules, workspaces) it knows."
  (interactive)
  (eglot-trx-require-active 'gopls/debug)
  (let ((views (eglot-trx-gopls--execute "gopls.views")))
    (eglot-trx-gopls--show
     "*gopls views*"
     (lambda ()
       (if (seq-empty-p views)
           (insert "No views.\n")
         (seq-doseq (v views)
           (insert (propertize (format "View %s" (plist-get v :ID))
                               'face 'bold)
                   (format " (%s)\n" (plist-get v :Type))
                   (format "  Root:   %s\n"
                           (eglot-trx-gopls--path (plist-get v :Root)))
                   (format "  Folder: %s\n"
                           (eglot-trx-gopls--path (plist-get v :Folder))))
           (let ((env (plist-get v :EnvOverlay)))
             (unless (seq-empty-p env)
               (insert "  Environment: "
                       (mapconcat #'identity env " ") "\n")))
           (insert "\n")))))))

(defun eglot-trx-gopls--insert-package-stats (title stats)
  "Insert the PackageStats STATS under TITLE."
  (insert (format "  %s: %d packages, %d modules, %d compiled Go files\
 (largest package: %d files)\n"
                  title
                  (or (plist-get stats :Packages) 0)
                  (or (plist-get stats :Modules) 0)
                  (or (plist-get stats :CompiledGoFiles) 0)
                  (or (plist-get stats :LargestPackage) 0))))

(defun eglot-trx-gopls-stats ()
  "Show gopls's memory use and statistics of its workspace."
  (interactive)
  (eglot-trx-require-active 'gopls/debug)
  (let ((mem (eglot-trx-gopls--execute "gopls.mem_stats"))
        (ws (eglot-trx-gopls--execute "gopls.workspace_stats")))
    (eglot-trx-gopls--show
     "*gopls stats*"
     (lambda ()
       (insert (propertize "Memory" 'face 'bold) "\n"
               (format "  Heap allocated: %s\n  Heap in use:    %s\n\
  Total allocated: %s\n\n"
                       (file-size-human-readable (or (plist-get mem :HeapAlloc) 0))
                       (file-size-human-readable (or (plist-get mem :HeapInUse) 0))
                       (file-size-human-readable (or (plist-get mem :TotalAlloc) 0))))
       (let ((files (plist-get ws :Files)))
         (insert (propertize "Files" 'face 'bold) "\n"
                 (format "  %d files, largest %s, %d unreadable\n\n"
                         (or (plist-get files :Total) 0)
                         (file-size-human-readable
                          (or (plist-get files :Largest) 0))
                         (or (plist-get files :Errs) 0))))
       (cl-loop for view across (or (plist-get ws :Views) [])
                for i from 1
                do (insert (propertize (format "View %d" i) 'face 'bold)
                           (format " (%s)\n"
                                   (plist-get view :GoCommandVersion)))
                (eglot-trx-gopls--insert-package-stats
                 "Workspace" (plist-get view :WorkspacePackages))
                (eglot-trx-gopls--insert-package-stats
                 "All" (plist-get view :AllPackages))
                (insert (format "  Diagnostics: %d\n\n"
                                (or (plist-get view :Diagnostics) 0))))))))

(defun eglot-trx-gopls-debug-server ()
  "Start gopls's debug web server if needed, and browse it.
It shows gopls's caches, sessions, memory and RPC traces."
  (interactive)
  (eglot-trx-require-active 'gopls/debug)
  (let* ((result (eglot-trx-gopls--execute "gopls.start_debugging"
                                           '(:Addr "")))
         (url (seq-find (lambda (u) (and (stringp u) (not (string-empty-p u))))
                        (plist-get result :URLs))))
    (unless url (user-error "The debug server of gopls did not start"))
    (message "Debug server of gopls: %s" url)
    (browse-url url)))

(eglot-trx-define-extension gopls/debug
  "Show gopls's views, statistics and debug server."
  :servers eglot-trx-gopls--server-names
  :capability '(:executeCommandProvider))

;;;; gopls/ignores

(defun eglot-trx-gopls--directory-filters (server)
  "Return directoryFilters for gopls SERVER, a vector.
gopls's default, and the directories ignored by eglot-trx-ignores in
its project.  gopls only knows the glob **, so patterns with other
wildcards, and those matching files, are left out."
  (vconcat
   (delete-dups
    (cons "-**/node_modules"
          (cl-loop for (anchored . glob)
                   in (eglot-trx-ignores-server-patterns server)
                   for dir = (string-trim-right glob "/+")
                   when (and (string-suffix-p "/" glob)
                             (not (string-match-p "[?[]" dir))
                             (cl-every (lambda (c)
                                         (or (equal c "**")
                                             (not (string-search "*" c))))
                                       (split-string dir "/")))
                   collect (concat "-" (if anchored "" "**/") dir))))))

(eglot-trx-define-extension gopls/ignores
  "Exclude the ignored directories from gopls (directoryFilters)."
  :servers eglot-trx-gopls--server-names
  :workspace-configuration
  (lambda (server)
    `(:gopls (:directoryFilters ,(eglot-trx-gopls--directory-filters server)))))

;;;; Keymap

(defvar-keymap eglot-trx-gopls-command-map
  :doc "Keymap for eglot-trx's gopls commands.
Not bound by default; e.g.
  (keymap-set eglot-trx-command-map \"G\" \\='eglot-trx-gopls-command-map)"
  "t" #'eglot-trx-gopls-test-at-point
  "T" #'eglot-trx-gopls-test-package
  "r" #'eglot-trx-gopls-test-rerun
  "i" #'eglot-trx-gopls-add-import
  "g" #'eglot-trx-gopls-go-get
  "m" #'eglot-trx-gopls-mod-tidy
  "G" #'eglot-trx-gopls-generate
  "v" #'eglot-trx-gopls-vulncheck
  "o" #'eglot-trx-gopls-toggle-compiler-details
  "l" #'eglot-trx-gopls-follow-link
  "w" #'eglot-trx-gopls-views
  "s" #'eglot-trx-gopls-stats
  "d" #'eglot-trx-gopls-debug-server)
(fset 'eglot-trx-gopls-command-map eglot-trx-gopls-command-map)

(provide 'eglot-trx-gopls)
;;; eglot-trx-gopls.el ends here
