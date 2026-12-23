;;; eglot-trx-rust-analyzer.el --- eglot-trx extensions for rust-analyzer  -*- lexical-binding: t; -*-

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

;; Extensions specific to rust-analyzer
;; (https://rust-analyzer.github.io), using its LSP extensions.  This
;; file is loaded automatically when a `rust-analyzer/...' extension
;; is enabled.
;;
;; `rust-analyzer/semantic-tokens' teaches Eglot rust-analyzer's
;; non-standard semantic token types (lifetimes, attributes, `self',
;; escape sequences, unresolved references...) and modifiers
;; (mutable, unsafe...), with faces you can customize.
;;
;; `rust-analyzer/commands' provides navigation commands: expand the
;; macro at point, open documentation, visit Cargo.toml or the parent
;; or child modules, reload the workspace.
;;
;; `rust-analyzer/debug' shows rust-analyzer's view of the code: the
;; syntax tree, HIR, MIR, item tree, crate graph and its status.
;;
;; `rust-analyzer/runnables' runs the tests, binaries and checks that
;; rust-analyzer finds around point, with `compile'.
;;
;; `rust-analyzer/code-lens' makes rust-analyzer offer code lenses
;; ("Run Test", "3 implementations") and runs their commands, which
;; rust-analyzer leaves to the client.  The generic `code-lens'
;; extension displays them.  The server must be restarted for this to
;; take effect.
;;
;; `rust-analyzer/server-status' shows in the mode line when
;; rust-analyzer is busy or has a problem (e.g. a Cargo.toml that
;; fails to load).  The server must be restarted for this to take
;; effect.
;;
;; `rust-analyzer/ignores' excludes the directories eglot-trx-ignores
;; ignores (see docs/IgnoreFiles.org) with files.excludeDirs.
;;
;; The commands are in `eglot-trx-rust-analyzer-command-map'.

;;; Code:

(require 'cl-lib)
(require 'compile)
(require 'eglot)
(require 'xref)
(require 'eglot-trx)
(require 'eglot-trx-ignores-eglot)

(defgroup eglot-trx-rust-analyzer nil
  "Extensions of eglot-trx for rust-analyzer."
  :group 'eglot-trx
  :prefix "eglot-trx-rust-analyzer-")

(defun eglot-trx-rust-analyzer--server-p (server)
  "Non-nil if SERVER runs rust-analyzer, judging by its command line."
  (eglot-trx-server-command-p server "rust-analyzer"))

;;;; rust-analyzer/semantic-tokens

(defface eglot-trx-rust-analyzer-lifetime
  '((t (:inherit font-lock-variable-name-face)))
  "Face for lifetimes (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-label
  '((t (:inherit font-lock-variable-name-face)))
  "Face for loop labels (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-self-keyword
  '((t (:inherit font-lock-keyword-face)))
  "Face for the `self' keyword (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-self-type-keyword
  '((t (:inherit font-lock-type-face)))
  "Face for the `Self' type (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-builtin-type
  '((t (:inherit font-lock-type-face)))
  "Face for primitive types such as i32 (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-type
  '((t (:inherit font-lock-type-face)))
  "Face for type aliases and unions (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-constant
  '((t (:inherit font-lock-constant-face)))
  "Face for constants, const parameters and booleans.
From rust-analyzer semantic tokens."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-character
  '((t (:inherit font-lock-string-face)))
  "Face for character literals (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-attribute
  '((t (:inherit font-lock-preprocessor-face)))
  "Face for attributes and derives (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-macro
  '((t (:inherit font-lock-preprocessor-face)))
  "Face for procedural macros and the `!' of macro calls.
From rust-analyzer semantic tokens."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-format-specifier
  '((t (:inherit font-lock-escape-face)))
  "Face for {} placeholders in format strings (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-escape-sequence
  '((t (:inherit font-lock-escape-face)))
  "Face for escape sequences in strings (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-invalid-escape-sequence
  '((t (:inherit font-lock-warning-face)))
  "Face for invalid escape sequences (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-unresolved-reference
  '((t (:underline (:style wave))))
  "Face for names rust-analyzer cannot resolve (semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-mutable
  '((t (:underline t)))
  "Face added to mutable variables and references.
From rust-analyzer semantic tokens."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-unsafe
  '((t (:inherit font-lock-warning-face)))
  "Face added to unsafe operations (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-consuming
  '((t nil))
  "Face added to variables moved by a call (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defface eglot-trx-rust-analyzer-intra-doc-link
  '((t (:inherit link)))
  "Face added to links to items in doc comments (rust-analyzer semantic tokens)."
  :group 'eglot-trx-rust-analyzer)

(defconst eglot-trx-rust-analyzer--token-types
  '(("lifetime" . eglot-trx-rust-analyzer-lifetime)
    ("label" . eglot-trx-rust-analyzer-label)
    ("selfKeyword" . eglot-trx-rust-analyzer-self-keyword)
    ("selfTypeKeyword" . eglot-trx-rust-analyzer-self-type-keyword)
    ("builtinType" . eglot-trx-rust-analyzer-builtin-type)
    ("typeAlias" . eglot-trx-rust-analyzer-type)
    ("union" . eglot-trx-rust-analyzer-type)
    ("const" . eglot-trx-rust-analyzer-constant)
    ("constParameter" . eglot-trx-rust-analyzer-constant)
    ("boolean" . eglot-trx-rust-analyzer-constant)
    ("character" . eglot-trx-rust-analyzer-character)
    ("attribute" . eglot-trx-rust-analyzer-attribute)
    ("attributeBracket" . eglot-trx-rust-analyzer-attribute)
    ("builtinAttribute" . eglot-trx-rust-analyzer-attribute)
    ("derive" . eglot-trx-rust-analyzer-attribute)
    ("deriveHelper" . eglot-trx-rust-analyzer-attribute)
    ("toolModule" . eglot-trx-rust-analyzer-attribute)
    ("procMacro" . eglot-trx-rust-analyzer-macro)
    ("macroBang" . eglot-trx-rust-analyzer-macro)
    ("formatSpecifier" . eglot-trx-rust-analyzer-format-specifier)
    ("escapeSequence" . eglot-trx-rust-analyzer-escape-sequence)
    ("invalidEscapeSequence"
     . eglot-trx-rust-analyzer-invalid-escape-sequence)
    ("unresolvedReference" . eglot-trx-rust-analyzer-unresolved-reference))
  "Semantic token types of rust-analyzer unknown to Eglot, with their faces.
Not included: punctuation and operator types, which are best left to
the major mode, and `static', whose face Eglot already defines (for
the modifier of the same name).")

(defconst eglot-trx-rust-analyzer--token-modifiers
  '(("mutable" . eglot-trx-rust-analyzer-mutable)
    ("unsafe" . eglot-trx-rust-analyzer-unsafe)
    ("consuming" . eglot-trx-rust-analyzer-consuming)
    ("intraDocLink" . eglot-trx-rust-analyzer-intra-doc-link))
  "Semantic token modifiers of rust-analyzer unknown to Eglot, with faces.")

(eglot-trx-define-extension rust-analyzer/semantic-tokens
  "Fontify rust-analyzer's extra semantic tokens (lifetimes, mut, unsafe...)."
  :servers '("rust-analyzer")
  :capability '(:semanticTokensProvider)
  :setup (lambda ()
           (eglot-trx-add-semtok 'rust-analyzer/semantic-tokens
                                 eglot-trx-rust-analyzer--token-types
                                 eglot-trx-rust-analyzer--token-modifiers))
  :teardown (lambda () (eglot-trx-remove-semtok 'rust-analyzer/semantic-tokens))
  :enable #'eglot-trx-semtok-refontify)

;;;; Helpers

(defun eglot-trx-rust-analyzer--request (method params)
  "Send request METHOD with PARAMS to the current server; return the result."
  (eglot--request (eglot--current-server-or-lose) method params))

(defun eglot-trx-rust-analyzer--position-params ()
  "Return LSP parameters for the document and position at point."
  (eglot--TextDocumentPositionParams))

(defun eglot-trx-rust-analyzer--display-mode ()
  "Major mode for showing Rust code: the current buffer's if possible."
  (if (provided-mode-derived-p major-mode '(rust-mode rust-ts-mode))
      major-mode
    #'prog-mode))

(defun eglot-trx-rust-analyzer--show (name text &optional mode)
  "Show TEXT in a help-like buffer called NAME, in major mode MODE.
The mode's hooks are not run, so that e.g. Eglot does not start in
the buffer.  Return the buffer."
  (let ((buf (get-buffer-create name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)
        (goto-char (point-min))
        (if mode
            (delay-mode-hooks (funcall mode))
          (fundamental-mode))
        (font-lock-ensure)
        (view-mode 1)))
    (display-buffer buf)
    buf))


;;;; rust-analyzer/commands

(defun eglot-trx-rust-analyzer--require (name &rest capability)
  "Signal a `user-error' unless extension NAME is active here.
Also check the server has CAPABILITY, a list of keywords."
  (eglot-trx-require-active name)
  (when (and capability
             (not (apply #'eglot-trx-server-capable
                         (eglot-current-server) capability)))
    (user-error "This rust-analyzer does not support %s"
                (mapconcat #'symbol-name capability "."))))

(defun eglot-trx-rust-analyzer-expand-macro ()
  "Show the recursive expansion of the macro call at point."
  (interactive)
  (eglot-trx-rust-analyzer--require 'rust-analyzer/commands)
  (let ((mode (eglot-trx-rust-analyzer--display-mode))
        (res (eglot-trx-rust-analyzer--request
              :rust-analyzer/expandMacro
              (eglot-trx-rust-analyzer--position-params))))
    (unless res (user-error "No macro call at point"))
    (eglot-trx-rust-analyzer--show
     "*rust-analyzer macro expansion*"
     (format "// Recursive expansion of %s\n\n%s"
             (plist-get res :name) (plist-get res :expansion))
     mode)))

(defcustom eglot-trx-rust-analyzer-prefer-local-docs t
  "If non-nil, open local documentation when it exists.
rust-analyzer knows where `cargo doc' and rustup put HTML docs; if
the file is missing, or this is nil, the web documentation is used."
  :type 'boolean
  :group 'eglot-trx-rust-analyzer)

(defun eglot-trx-rust-analyzer--docs-url (res &optional web)
  "Return the URL to open for an externalDocs result RES.
RES is a URL string or a plist with :web and :local.  If WEB, ignore
local documentation."
  (if (stringp res)
      res
    (let ((local (plist-get res :local)))
      (if (and local (not web) eglot-trx-rust-analyzer-prefer-local-docs
               (file-exists-p (eglot-uri-to-path local)))
          local
        (or (plist-get res :web) local)))))

(defun eglot-trx-rust-analyzer-open-docs (&optional web)
  "Open the documentation of the item at point in a browser.
Local documentation is preferred if it exists (see
`eglot-trx-rust-analyzer-prefer-local-docs'); with prefix argument
WEB, open the documentation on the web."
  (interactive "P")
  (eglot-trx-rust-analyzer--require 'rust-analyzer/commands
                                    :experimental :externalDocs)
  (let ((url (eglot-trx-rust-analyzer--docs-url
              (eglot-trx-rust-analyzer--request
               :experimental/externalDocs
               (eglot-trx-rust-analyzer--position-params))
              web)))
    (unless url (user-error "No documentation for the item at point"))
    (browse-url url)))

(defun eglot-trx-rust-analyzer-open-cargo-toml ()
  "Visit the Cargo.toml of the current crate."
  (interactive)
  (eglot-trx-rust-analyzer--require 'rust-analyzer/commands
                                    :experimental :openCargoToml)
  (eglot-trx-show-locations
   (eglot-trx-rust-analyzer--request
    :experimental/openCargoToml
    `(:textDocument ,(eglot--TextDocumentIdentifier)))
   "Cargo.toml"))

(defun eglot-trx-rust-analyzer-parent-module ()
  "Go to the declaration of the current module in its parent.
For a crate root, go to where crates depending on it are declared."
  (interactive)
  (eglot-trx-rust-analyzer--require 'rust-analyzer/commands
                                    :experimental :parentModule)
  (eglot-trx-show-locations
   (eglot-trx-rust-analyzer--request
    :experimental/parentModule (eglot-trx-rust-analyzer--position-params))
   "parent module"))

(defun eglot-trx-rust-analyzer-child-modules ()
  "Go to the declaration of a child module of the module around point."
  (interactive)
  (eglot-trx-rust-analyzer--require 'rust-analyzer/commands
                                    :experimental :childModules)
  (eglot-trx-show-locations
   (eglot-trx-rust-analyzer--request
    :experimental/childModules (eglot-trx-rust-analyzer--position-params))
   "child module"))

(defun eglot-trx-rust-analyzer--notify-done (method done)
  "Send METHOD to the current server; when it is done, show DONE."
  (jsonrpc-async-request
   (eglot--current-server-or-lose) method nil
   :success-fn (lambda (_) (message "%s" done))
   :error-fn (lambda (err)
               (message "rust-analyzer: %s failed: %s"
                        method (plist-get err :message)))))

(defun eglot-trx-rust-analyzer-reload-workspace ()
  "Reload the workspace, e.g. after changing Cargo.toml."
  (interactive)
  (eglot-trx-rust-analyzer--require 'rust-analyzer/commands)
  (eglot-trx-rust-analyzer--notify-done
   :rust-analyzer/reloadWorkspace "rust-analyzer: workspace reloaded"))

(defun eglot-trx-rust-analyzer-rebuild-proc-macros ()
  "Rebuild build scripts and procedural macros."
  (interactive)
  (eglot-trx-rust-analyzer--require 'rust-analyzer/commands)
  (eglot-trx-rust-analyzer--notify-done
   :rust-analyzer/rebuildProcMacros
   "rust-analyzer: build scripts and proc macros rebuilt"))

(eglot-trx-define-extension rust-analyzer/commands
  "Expand macros, open docs, go to Cargo.toml and parent/child modules."
  :servers '("rust-analyzer")
  :client-capabilities
  (lambda (server)
    ;; Have experimental/externalDocs return local docs too.
    (when (eglot-trx-rust-analyzer--server-p server)
      '(:experimental (:localDocs t)))))

;;;; rust-analyzer/debug

(defun eglot-trx-rust-analyzer--view (method name &optional mode position)
  "Show the result of METHOD in buffer NAME, in major mode MODE.
The request is about the current document, and the position at
point if POSITION."
  (eglot-trx-rust-analyzer--require 'rust-analyzer/debug)
  (let ((res (eglot-trx-rust-analyzer--request
              method
              (if position
                  (eglot-trx-rust-analyzer--position-params)
                `(:textDocument ,(eglot--TextDocumentIdentifier))))))
    (eglot-trx-rust-analyzer--show name (or res "") mode)))

(defun eglot-trx-rust-analyzer-view-hir ()
  "Show the HIR of the function at point."
  (interactive)
  (eglot-trx-rust-analyzer--view :rust-analyzer/viewHir
                                 "*rust-analyzer HIR*" nil t))

(defun eglot-trx-rust-analyzer-view-mir ()
  "Show the MIR of the function at point."
  (interactive)
  (eglot-trx-rust-analyzer--view :rust-analyzer/viewMir
                                 "*rust-analyzer MIR*" nil t))

(defun eglot-trx-rust-analyzer-interpret-function ()
  "Run the function at point in rust-analyzer's MIR interpreter."
  (interactive)
  (eglot-trx-rust-analyzer--view :rust-analyzer/interpretFunction
                                 "*rust-analyzer interpret*" nil t))

(defun eglot-trx-rust-analyzer-view-item-tree ()
  "Show the item tree of the current file."
  (interactive)
  (eglot-trx-rust-analyzer--view :rust-analyzer/viewItemTree
                                 "*rust-analyzer item tree*"
                                 (eglot-trx-rust-analyzer--display-mode)))

(defun eglot-trx-rust-analyzer-status ()
  "Show rust-analyzer's description of its state for the current file."
  (interactive)
  (eglot-trx-rust-analyzer--view :rust-analyzer/analyzerStatus
                                 "*rust-analyzer status*"))

(defun eglot-trx-rust-analyzer-view-crate-graph (&optional full)
  "Show the crate graph of the workspace, in Graphviz dot format.
With prefix argument FULL, include the standard library and other
dependencies outside the workspace."
  (interactive "P")
  (eglot-trx-rust-analyzer--require 'rust-analyzer/debug)
  (eglot-trx-rust-analyzer--show
   "*rust-analyzer crate graph*"
   (eglot-trx-rust-analyzer--request :rust-analyzer/viewCrateGraph
                                     `(:full ,(if full t :json-false)))
   (and (fboundp 'graphviz-dot-mode) 'graphviz-dot-mode)))

(define-button-type 'eglot-trx-rust-analyzer-syntax
  'action #'eglot-trx-rust-analyzer--syntax-visit
  'follow-link t
  'face nil
  'help-echo "mouse-2, RET: show in source")

(defun eglot-trx-rust-analyzer--syntax-visit (button)
  "Show the source of the syntax tree element at BUTTON."
  (let ((buf (button-get button 'source))
        (beg (button-get button 'beg))
        (end (button-get button 'end)))
    (unless (buffer-live-p buf) (user-error "Source buffer is gone"))
    (pop-to-buffer buf)
    (goto-char beg)
    (push-mark end nil t)))

(defun eglot-trx-rust-analyzer--insert-syntax (node source depth)
  "Insert the syntax tree NODE at DEPTH, a plist from viewSyntaxTree.
SOURCE is the buffer the tree describes; offsets are its UTF-8 byte
offsets.  Tokens show their text."
  (pcase-let* ((`[,beg-byte ,beg-line ,beg-col] (plist-get node :start))
               (`[,end-byte ,end-line ,end-col] (plist-get node :end))
               (pos (lambda (byte)
                      (with-current-buffer source
                        (min (or (byte-to-position (1+ byte)) (point-max))
                             (1+ (buffer-size))))))
               (beg (funcall pos beg-byte))
               (end (funcall pos end-byte)))
    (insert (make-string (* 2 depth) ?\s))
    (insert-text-button
     (format "%s@%d:%d..%d:%d" (plist-get node :kind)
             (1+ beg-line) beg-col (1+ end-line) end-col)
     'type 'eglot-trx-rust-analyzer-syntax
     'source source 'beg beg 'end end)
    (when (equal (plist-get node :type) "Token")
      (insert " "
              (propertize
               (prin1-to-string
                (with-current-buffer source
                  (save-restriction
                    (widen)
                    (buffer-substring-no-properties beg end))))
               'face 'font-lock-string-face)))
    (insert "\n")
    (cl-loop for child across (plist-get node :children)
             do (eglot-trx-rust-analyzer--insert-syntax
                 child source (1+ depth)))))

(defun eglot-trx-rust-analyzer-view-syntax-tree ()
  "Show the syntax tree of the current file.
Each element is a button that shows its source."
  (interactive)
  (eglot-trx-rust-analyzer--require 'rust-analyzer/debug)
  (let* ((source (current-buffer))
         (res (eglot-trx-rust-analyzer--request
               :rust-analyzer/viewSyntaxTree
               `(:textDocument ,(eglot--TextDocumentIdentifier))))
         (tree (ignore-errors
                 (json-parse-string res :object-type 'plist
                                    :array-type 'array)))
         (buf (get-buffer-create "*rust-analyzer syntax tree*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (special-mode)
        ;; Older rust-analyzers send text rather than JSON.
        (if tree
            (eglot-trx-rust-analyzer--insert-syntax tree source 0)
          (insert (or res "")))
        (goto-char (point-min))))
    (display-buffer buf)))

(eglot-trx-define-extension rust-analyzer/debug
  "View rust-analyzer's syntax tree, HIR, MIR, item tree, crate graph, status."
  :servers '("rust-analyzer"))

;;;; rust-analyzer/runnables

(defun eglot-trx-rust-analyzer--runnable-command (runnable)
  "Return (COMMAND DIRECTORY ENVIRONMENT) to run RUNNABLE.
RUNNABLE is a plist from experimental/runnables.  COMMAND is a shell
command, ENVIRONMENT a list of \"VAR=VALUE\" strings."
  (let* ((args (plist-get runnable :args))
         (argv
          (pcase (plist-get runnable :kind)
            ("cargo"
             (append (list (or (plist-get args :overrideCargo) "cargo"))
                     (plist-get args :cargoArgs)
                     (plist-get args :cargoExtraArgs)
                     (let ((exe (plist-get args :executableArgs)))
                       (and (cl-plusp (length exe))
                            (cons "--" (append exe nil))))))
            ("shell"
             (cons (plist-get args :program)
                   (append (plist-get args :args) nil)))
            (kind (user-error "Unsupported kind of runnable: %s" kind)))))
    (list (mapconcat #'shell-quote-argument
                     (mapcar (lambda (a) (format "%s" a)) argv)
                     " ")
          (file-name-as-directory
           (or (plist-get args :cwd) (plist-get args :workspaceRoot)
               default-directory))
          (cl-loop for (k v) on (plist-get args :environment) by #'cddr
                   collect (format "%s=%s" (substring (symbol-name k) 1) v)))))

(defvar eglot-trx-rust-analyzer--last-run nil
  "The (COMMAND DIRECTORY ENVIRONMENT) last run by `eglot-trx-rust-analyzer-run'.")

(defun eglot-trx-rust-analyzer--compile (spec)
  "Run SPEC, a (COMMAND DIRECTORY ENVIRONMENT) list, with `compile'."
  (pcase-let ((`(,command ,dir ,env) spec))
    (setq eglot-trx-rust-analyzer--last-run spec)
    (let ((default-directory dir)
          (compilation-environment (append env compilation-environment)))
      (compilation-start command))))

(defun eglot-trx-rust-analyzer--runnables ()
  "Return the runnables rust-analyzer offers at point, as a list."
  (append (eglot-trx-rust-analyzer--request
           :experimental/runnables
           (eglot-trx-rust-analyzer--position-params))
          nil))

(defun eglot-trx-rust-analyzer-run ()
  "Run a test, binary or check that rust-analyzer offers at point.
The first offered, usually the innermost test or binary at point, is
the default.  It runs with `compile', so \\[recompile] in its buffer
runs it again."
  (interactive)
  (eglot-trx-rust-analyzer--require 'rust-analyzer/runnables)
  (let* ((runnables (or (eglot-trx-rust-analyzer--runnables)
                        (user-error "Nothing to run here")))
         (labels (mapcar (lambda (r) (cons (plist-get r :label) r))
                         runnables))
         (choice (completing-read
                  (format-prompt "Run" (caar labels))
                  labels nil t nil nil (caar labels))))
    (eglot-trx-rust-analyzer--compile
     (eglot-trx-rust-analyzer--runnable-command
      (cdr (assoc choice labels))))))

(defun eglot-trx-rust-analyzer-rerun ()
  "Run again what `eglot-trx-rust-analyzer-run' last ran."
  (interactive)
  (eglot-trx-rust-analyzer--compile
   (or eglot-trx-rust-analyzer--last-run
       (user-error "Nothing has been run yet"))))

(eglot-trx-define-extension rust-analyzer/runnables
  "Run tests, binaries and cargo checks around point with `compile'."
  :servers '("rust-analyzer")
  :capability '(:experimental :runnables))

;;;; rust-analyzer/code-lens

(defun eglot-trx-rust-analyzer--run-single (_server args)
  "Handle rust-analyzer.runSingle: run the runnable in ARGS."
  (eglot-trx-rust-analyzer--compile
   (eglot-trx-rust-analyzer--runnable-command (car args))))

(defun eglot-trx-rust-analyzer--show-references (_server args)
  "Handle rust-analyzer.showReferences: ARGS is (URI POSITION LOCATIONS)."
  (eglot-trx-show-locations (nth 2 args) "reference"))

(defun eglot-trx-rust-analyzer--goto-location (_server args)
  "Handle rust-analyzer.gotoLocation: ARGS is (LOCATION-LINK)."
  (eglot-trx-show-locations (car args) "location"))

(defconst eglot-trx-rust-analyzer--client-commands
  '(("rust-analyzer.runSingle" . eglot-trx-rust-analyzer--run-single)
    ("rust-analyzer.showReferences" . eglot-trx-rust-analyzer--show-references)
    ("rust-analyzer.gotoLocation" . eglot-trx-rust-analyzer--goto-location))
  "Client-side commands of rust-analyzer that eglot-trx implements.
rust-analyzer only offers lenses whose commands the client supports;
\"rust-analyzer.debugSingle\" is not one, so there are no Debug lenses.")

(eglot-trx-define-extension rust-analyzer/code-lens
  "Run and implementations lenses (needs the `code-lens' extension)."
  :servers '("rust-analyzer")
  :client-capabilities
  (lambda (server)
    (when (eglot-trx-rust-analyzer--server-p server)
      `(:experimental
        (:commands
         (:commands ,(vconcat (mapcar #'car eglot-trx-rust-analyzer--client-commands)))))))
  :setup (lambda ()
           (pcase-dolist (`(,name . ,fn) eglot-trx-rust-analyzer--client-commands)
             (eglot-trx-add-client-command name fn)))
  :teardown (lambda ()
              (dolist (c eglot-trx-rust-analyzer--client-commands)
                (eglot-trx-remove-client-command (car c)))))

;;;; rust-analyzer/server-status

(defcustom eglot-trx-rust-analyzer-show-busy t
  "If non-nil, the mode line shows when rust-analyzer is busy.
Problems (health \"warning\" or \"error\") are always shown."
  :type 'boolean
  :group 'eglot-trx-rust-analyzer)

(defvar eglot-trx-rust-analyzer--status (make-hash-table :test #'eq
                                                         :weakness 'key)
  "The last experimental/serverStatus params of each server.")

(defun eglot-trx-rust-analyzer--status-string (status)
  "Return the mode line string for STATUS, a serverStatus params plist."
  (let ((health (plist-get status :health))
        (message (plist-get status :message))
        (busy (eq (plist-get status :quiescent) :json-false)))
    (cond ((member health '("warning" "error"))
           (propertize (concat "ra:" health)
                       'face (if (equal health "error") 'error 'warning)
                       'help-echo (concat (or message health)
                                          "\nmouse-1: details")
                       'mouse-face 'mode-line-highlight
                       'keymap (let ((map (make-sparse-keymap)))
                                 (keymap-set map "<mode-line> <mouse-1>"
                                             #'eglot-trx-rust-analyzer-health)
                                 map)))
          ((and busy eglot-trx-rust-analyzer-show-busy)
           (propertize "ra:busy" 'face 'shadow
                       'help-echo (or message "rust-analyzer is working")))
          (t ""))))

(defvar eglot-trx-rust-analyzer-mode-line
  '(:eval (when-let* ((server (eglot-current-server))
                      ((eglot-trx-active-p 'rust-analyzer/server-status)))
            (eglot-trx-rust-analyzer--status-string
             (gethash server eglot-trx-rust-analyzer--status))))
  "Mode line construct showing rust-analyzer's status.
Added to `eglot-mode-line-format' in buffers where the
`rust-analyzer/server-status' extension is active.")
(put 'eglot-trx-rust-analyzer-mode-line 'risky-local-variable t)

(cl-defmethod eglot-handle-notification
  (server (_method (eql experimental/serverStatus)) &rest status
          &key health message &allow-other-keys)
  "Record STATUS from SERVER, and report HEALTH problems and their MESSAGE."
  (let ((old (gethash server eglot-trx-rust-analyzer--status)))
    (puthash server status eglot-trx-rust-analyzer--status)
    (when (and (not (equal health "ok"))
               (not (equal health (plist-get old :health))))
      (message "rust-analyzer: %s" (or message health)))
    (unless (equal-including-properties
             (eglot-trx-rust-analyzer--status-string old)
             (eglot-trx-rust-analyzer--status-string status))
      (eglot-trx-update-server-mode-lines server))))

(defun eglot-trx-rust-analyzer-health ()
  "Describe rust-analyzer's health, as last reported."
  (interactive)
  (let ((status (or (gethash (eglot--current-server-or-lose)
                             eglot-trx-rust-analyzer--status)
                    (user-error "No status reported by rust-analyzer yet"))))
    (with-help-window "*rust-analyzer health*"
      (princ (format "Health: %s\nBusy: %s\n\n%s\n"
                     (plist-get status :health)
                     (if (eq (plist-get status :quiescent) :json-false)
                         "yes" "no")
                     (or (plist-get status :message) ""))))))

(defun eglot-trx-rust-analyzer--status-enable ()
  "Show rust-analyzer's status in this buffer's mode line."
  (unless (memq 'eglot-trx-rust-analyzer-mode-line eglot-mode-line-format)
    (setq-local eglot-mode-line-format
                (append eglot-mode-line-format
                        '(eglot-trx-rust-analyzer-mode-line)))))

(defun eglot-trx-rust-analyzer--status-disable ()
  "Undo `eglot-trx-rust-analyzer--status-enable'."
  (when (local-variable-p 'eglot-mode-line-format)
    (setq-local eglot-mode-line-format
                (remq 'eglot-trx-rust-analyzer-mode-line
                      eglot-mode-line-format))))

(eglot-trx-define-extension rust-analyzer/server-status
  "Show in the mode line when rust-analyzer is busy or unhealthy."
  :servers '("rust-analyzer")
  :client-capabilities
  (lambda (server)
    (when (eglot-trx-rust-analyzer--server-p server)
      '(:experimental (:serverStatusNotification t))))
  :enable #'eglot-trx-rust-analyzer--status-enable
  :disable #'eglot-trx-rust-analyzer--status-disable)

;;;; rust-analyzer/ignores

(defun eglot-trx-rust-analyzer--exclude-dirs (server)
  "Return the directories rust-analyzer SERVER should exclude, a vector.
They are those ignored by eglot-trx-ignores in its project, relative
to the root, for files.excludeDirs.  rust-analyzer takes no globs, so
only the patterns naming a fixed directory are used."
  (vconcat
   (cl-loop for (anchored . glob) in (eglot-trx-ignores-server-patterns server)
            when (and anchored (not (string-match-p "[*?[]" glob)))
            collect (string-trim-right glob "/+"))))

(eglot-trx-define-extension rust-analyzer/ignores
  "Exclude the ignored directories from rust-analyzer (files.excludeDirs)."
  :servers '("rust-analyzer")
  :init-options
  (lambda (server)
    (when (eglot-trx-rust-analyzer--server-p server)
      `(:files (:excludeDirs ,(eglot-trx-rust-analyzer--exclude-dirs server)))))
  :workspace-configuration
  (lambda (server)
    `(:rust-analyzer
      (:files (:excludeDirs ,(eglot-trx-rust-analyzer--exclude-dirs server))))))

;;;; Keymap

(defvar-keymap eglot-trx-rust-analyzer-command-map
  :doc "Keymap for eglot-trx's rust-analyzer commands.
Not bound by default; e.g.
  (keymap-set eglot-trx-command-map \"R\" \\='eglot-trx-rust-analyzer-command-map)"
  "m" #'eglot-trx-rust-analyzer-expand-macro
  "d" #'eglot-trx-rust-analyzer-open-docs
  "c" #'eglot-trx-rust-analyzer-open-cargo-toml
  "p" #'eglot-trx-rust-analyzer-parent-module
  "C" #'eglot-trx-rust-analyzer-child-modules
  "r" #'eglot-trx-rust-analyzer-run
  "R" #'eglot-trx-rust-analyzer-rerun
  "w" #'eglot-trx-rust-analyzer-reload-workspace
  "P" #'eglot-trx-rust-analyzer-rebuild-proc-macros
  "h" #'eglot-trx-rust-analyzer-health
  "s" #'eglot-trx-rust-analyzer-view-syntax-tree
  "H" #'eglot-trx-rust-analyzer-view-hir
  "M" #'eglot-trx-rust-analyzer-view-mir
  "i" #'eglot-trx-rust-analyzer-view-item-tree
  "g" #'eglot-trx-rust-analyzer-view-crate-graph
  "I" #'eglot-trx-rust-analyzer-interpret-function
  "S" #'eglot-trx-rust-analyzer-status)
(fset 'eglot-trx-rust-analyzer-command-map eglot-trx-rust-analyzer-command-map)

(provide 'eglot-trx-rust-analyzer)
;;; eglot-trx-rust-analyzer.el ends here
