;;; eglot-trx-typescript.el --- eglot-trx extensions for TypeScript's native language server  -*- lexical-binding: t; -*-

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

;; Extensions specific to the native language server of TypeScript 7
;; (`tsc --lsp --stdio', formerly typescript-go's `tsgo'), for
;; TypeScript and JavaScript.  This file is loaded automatically when
;; a `typescript/...' extension is enabled.  The server calls itself
;; "typescript" in its serverInfo.
;;
;; `typescript/source-actions' provides commands for the source
;; actions the server only offers when asked for them by kind:
;; organize imports, sort imports, remove unused imports and fix all.
;; They can also be applied before saving.
;;
;; `typescript/source-definition' goes to the JavaScript source of a
;; definition rather than its declaration in a .d.ts file.
;;
;; `typescript/project-info' visits the tsconfig.json (or
;; jsconfig.json) that the current file belongs to.
;;
;; `typescript/code-lens' turns on the server's references and
;; implementations code lenses and runs their command, which the
;; server leaves to the client.  The generic `code-lens' extension
;; displays them.  The server must be restarted for this to take
;; effect.
;;
;; `typescript/inlay-hints' turns on the server's inlay hints (all
;; off by default), which Eglot then shows.
;;
;; `typescript/format-settings' tells the server the buffer's
;; indentation, both for formatting (Eglot sends `tab-width', not the
;; indentation step) and for the code that code actions generate.
;;
;; `typescript/auto-close-tags' inserts the closing tag of a JSX
;; element when its opening tag is typed.
;;
;; `typescript/semantic-tokens' teaches Eglot the server's
;; non-standard `local' token modifier.
;;
;; The commands are in `eglot-trx-typescript-command-map'.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'jsonrpc)
(require 'xref)
(require 'eglot-trx)

(defgroup eglot-trx-typescript nil
  "Extensions of eglot-trx for TypeScript's native language server."
  :group 'eglot-trx
  :prefix "eglot-trx-typescript-")

(defconst eglot-trx-typescript--server-names '("typescript")
  "The names TypeScript's native language server reports in its serverInfo.")

(defun eglot-trx-typescript--server-p (server)
  "Non-nil if SERVER is TypeScript's native language server.
Before initialization, judge by its command line: tsc, or tsgo (the
name of the preview releases), with the --lsp option."
  (or (member (eglot-trx-server-name server) eglot-trx-typescript--server-names)
      (eglot-trx-server-command-p server "tsc" "--lsp")
      (eglot-trx-server-command-p server "tsgo" "--lsp")))

(defun eglot-trx-typescript--live-servers ()
  "Return the running TypeScript servers."
  (cl-loop for servers being the hash-values of eglot--servers-by-project
           append (cl-remove-if-not
                   (lambda (s) (and (jsonrpc-running-p s)
                                    (eglot-trx-typescript--server-p s)))
                   servers)))

(defun eglot-trx-typescript--set-and-signal (symbol value)
  "Set SYMBOL to VALUE and send the configuration to running servers.
For options that are part of the workspace configuration."
  (set-default-toplevel-value symbol value)
  (dolist (server (eglot-trx-typescript--live-servers))
    (ignore-errors (eglot-signal-didChangeConfiguration server))))

(defun eglot-trx-typescript--bool (value)
  "Return t if VALUE is non-nil, else :json-false."
  (if value t :json-false))

;;;; typescript/semantic-tokens

(defface eglot-trx-typescript-local
  '((t nil))
  "Face added to local variables and parameters (TypeScript semantic tokens).
Empty by default: customize it to tell locals from other variables."
  :group 'eglot-trx-typescript)

(defconst eglot-trx-typescript--token-modifiers
  '(("local" . eglot-trx-typescript-local))
  "Semantic token modifiers of the TypeScript server unknown to Eglot.
Its token types are all standard; the server only uses those the
client advertises.")

(eglot-trx-define-extension typescript/semantic-tokens
  "Fontify the server's `local' semantic token modifier."
  :servers eglot-trx-typescript--server-names
  :capability '(:semanticTokensProvider)
  :setup (lambda ()
           (eglot-trx-add-semtok 'typescript/semantic-tokens nil
                                 eglot-trx-typescript--token-modifiers))
  :teardown (lambda () (eglot-trx-remove-semtok 'typescript/semantic-tokens))
  :enable #'eglot-trx-semtok-refontify)

;;;; typescript/source-actions

(defconst eglot-trx-typescript--source-action-kinds
  '((organize-imports . "source.organizeImports.ts")
    (sort-imports . "source.sortImports.ts")
    (remove-unused-imports . "source.removeUnusedImports.ts")
    (fix-all . "source.fixAll.ts"))
  "The source code actions of the server, by name, with their kinds.
The server only offers them when asked for by kind.")

(defcustom eglot-trx-typescript-source-actions-on-save nil
  "Source actions to apply before saving a buffer, in order.
Each is one of `organize-imports' (remove unused imports and sort
them), `sort-imports', `remove-unused-imports' and `fix-all' (apply
the fixes that are safe to apply everywhere, such as adding missing
imports).  Used where the `typescript/source-actions' extension is
active; the edits are applied without confirmation."
  :type '(repeat (choice (const :tag "Organize imports" organize-imports)
                         (const :tag "Sort imports" sort-imports)
                         (const :tag "Remove unused imports"
                                remove-unused-imports)
                         (const :tag "Fix all" fix-all)))
  :group 'eglot-trx-typescript)

(defcustom eglot-trx-typescript-source-actions-timeout 1
  "Seconds that the source actions before saving may take, in all.
When they take longer, those not applied yet are skipped, with a
message, and the buffer is saved.  If nil, wait as long as it takes.
Used with `eglot-trx-typescript-source-actions-on-save'; the commands
applying source actions always wait."
  :type '(choice (number :tag "Seconds") (const :tag "No limit" nil))
  :group 'eglot-trx-typescript)

(defun eglot-trx-typescript--source-actions (name)
  "Return the source actions of kind NAME the server offers here.
NAME is a key of `eglot-trx-typescript--source-action-kinds'."
  (let ((kind (or (alist-get name eglot-trx-typescript--source-action-kinds)
                  (error "Unknown source action `%s'" name))))
    (eglot-code-actions (point) (point) kind)))

(defun eglot-trx-typescript--apply-source-action (name)
  "Apply the source action NAME to the current buffer.
Return the actions applied, nil if the server offered none."
  (let ((server (eglot--current-server-or-lose))
        (actions (eglot-trx-typescript--source-actions name)))
    (dolist (action actions)
      (eglot-execute server action))
    actions))

(defun eglot-trx-typescript--source-action-command (name what)
  "Apply the source action NAME, described as WHAT in messages."
  (eglot-trx-require-active 'typescript/source-actions)
  (unless (eglot-trx-typescript--apply-source-action name)
    (message "Nothing to %s" what)))

(defun eglot-trx-typescript-organize-imports ()
  "Remove the unused imports of the buffer and sort the others."
  (interactive)
  (eglot-trx-typescript--source-action-command 'organize-imports
                                               "organize"))

(defun eglot-trx-typescript-sort-imports ()
  "Sort the imports of the buffer."
  (interactive)
  (eglot-trx-typescript--source-action-command 'sort-imports "sort"))

(defun eglot-trx-typescript-remove-unused-imports ()
  "Remove the unused imports of the buffer."
  (interactive)
  (eglot-trx-typescript--source-action-command 'remove-unused-imports
                                               "remove"))

(defun eglot-trx-typescript-fix-all ()
  "Apply the fixes the server can make everywhere in the buffer.
These include adding missing imports and implementing the missing
members of interfaces."
  (interactive)
  (eglot-trx-typescript--source-action-command 'fix-all "fix"))

(defun eglot-trx-typescript--before-save ()
  "Apply `eglot-trx-typescript-source-actions-on-save'.
Stop after `eglot-trx-typescript-source-actions-timeout' seconds."
  (when (and eglot-trx-typescript-source-actions-on-save
             (eglot-trx-active-p 'typescript/source-actions))
    (let ((eglot-confirm-server-edits nil)
          (left eglot-trx-typescript-source-actions-on-save))
      (cl-flet ((apply-all ()
                  (while left
                    (with-demoted-errors "eglot-trx-typescript: %S"
                      (eglot-trx-typescript--apply-source-action (car left)))
                    (pop left))))
        (if (null eglot-trx-typescript-source-actions-timeout)
            (apply-all)
          ;; Each action takes up to three requests, which Eglot sends
          ;; without a timeout: limit them together.  This only
          ;; interrupts waiting, and leaving `jsonrpc-request' that way
          ;; drops the request, so a late reply changes nothing.
          (with-timeout
              (eglot-trx-typescript-source-actions-timeout
               (message "eglot-trx: no answer within %ss; saving without %s"
                        eglot-trx-typescript-source-actions-timeout
                        (mapconcat #'symbol-name left ", ")))
            (apply-all)))))))

(eglot-trx-define-extension typescript/source-actions
  "Organize, sort or remove unused imports, fix all; optionally on save."
  :servers eglot-trx-typescript--server-names
  :capability '(:codeActionProvider)
  :enable (lambda ()
            (add-hook 'before-save-hook #'eglot-trx-typescript--before-save
                      nil t))
  :disable (lambda ()
             (remove-hook 'before-save-hook #'eglot-trx-typescript--before-save
                          t)))

;;;; typescript/source-definition

(defun eglot-trx-typescript-find-source-definition ()
  "Go to the source of the definition at point.
Unlike `xref-find-definitions', which goes to the declarations of
libraries in their .d.ts files, go to their JavaScript
implementation, when the server can find it."
  (interactive)
  (eglot-trx-require-active 'typescript/source-definition)
  (eglot-trx-show-locations
   (eglot--request (eglot--current-server-or-lose)
                   :custom/textDocument/sourceDefinition
                   (eglot--TextDocumentPositionParams))
   "source definition"))

(eglot-trx-define-extension typescript/source-definition
  "Command going to the JavaScript source of a definition, not its .d.ts."
  :servers eglot-trx-typescript--server-names
  :capability '(:experimental :customSourceDefinitionProvider))

;;;; typescript/project-info

(defun eglot-trx-typescript--config-file ()
  "Return the tsconfig.json or jsconfig.json of the current file, or nil.
Nil means the file belongs to an inferred project."
  (let* ((res (eglot--request (eglot--current-server-or-lose)
                              :custom/projectInfo
                              `(:textDocument ,(eglot--TextDocumentIdentifier))))
         (file (plist-get res :configFilePath)))
    (and (stringp file) (not (string-empty-p file)) file)))

(defun eglot-trx-typescript-visit-tsconfig (&optional show)
  "Visit the tsconfig.json or jsconfig.json the current file belongs to.
This is the configuration of the project the server uses for the
file, which need not be the nearest one.  With prefix argument SHOW,
only show its name."
  (interactive "P")
  (eglot-trx-require-active 'typescript/project-info)
  (let ((file (or (eglot-trx-typescript--config-file)
                  (user-error "%s is in no configured project \
\(no tsconfig.json or jsconfig.json includes it)"
                              (buffer-name)))))
    (if show
        (message "%s" (abbreviate-file-name file))
      (xref-push-marker-stack)
      (find-file file))))

(eglot-trx-define-extension typescript/project-info
  "Command visiting the tsconfig.json of the current file's project."
  :servers eglot-trx-typescript--server-names)

;;;; typescript/code-lens

(defconst eglot-trx-typescript--show-locations-command
  "eglot-trx.typescript.showLocations"
  "The client command the server's lenses run, as eglot-trx names it.
The server lets the client choose the name, with the
codeLensShowLocationsCommandName initialization option.")

(defcustom eglot-trx-typescript-references-code-lens t
  "Which declarations get a lens with the number of their references.
nil means none; t exported functions and variables, classes,
interfaces, type aliases, enums and their members; `all-functions'
also the functions that are not exported.  Used with the
`typescript/code-lens' extension.  Setting this with Customize or
`setopt' updates running servers."
  :type '(choice (const :tag "None" nil)
                 (const :tag "Exported functions, types and members" t)
                 (const :tag "Also unexported functions" all-functions))
  :set #'eglot-trx-typescript--set-and-signal
  :group 'eglot-trx-typescript)

(defcustom eglot-trx-typescript-implementations-code-lens t
  "Which declarations get a lens with the number of their implementations.
nil means none; t interfaces, and abstract classes and members.  A
list adds to these: `interface-methods', the methods of interfaces,
and `class-methods', the methods of classes, except private ones.
Used with the `typescript/code-lens' extension.  Setting this with
Customize or `setopt' updates running servers."
  :type '(choice (const :tag "None" nil)
                 (const :tag "Interfaces and abstract members" t)
                 (set :tag "Interfaces, abstract members and"
                      (const :tag "Methods of interfaces" interface-methods)
                      (const :tag "Methods of classes" class-methods)))
  :set #'eglot-trx-typescript--set-and-signal
  :group 'eglot-trx-typescript)

(defun eglot-trx-typescript--code-lens-configuration (_server)
  "Return the workspace configuration enabling the server's code lenses."
  (let* ((refs eglot-trx-typescript-references-code-lens)
         (impls eglot-trx-typescript-implementations-code-lens)
         (extra (and (consp impls) impls)))
    `(:js/ts
      (:referencesCodeLens
       (:enabled ,(eglot-trx-typescript--bool refs)
        :showOnAllFunctions ,(eglot-trx-typescript--bool
                              (eq refs 'all-functions)))
       :implementationsCodeLens
       (:enabled ,(eglot-trx-typescript--bool impls)
        :showOnInterfaceMethods ,(eglot-trx-typescript--bool
                                  (memq 'interface-methods extra))
        :showOnAllClassMethods ,(eglot-trx-typescript--bool
                                 (memq 'class-methods extra)))))))

(defun eglot-trx-typescript--show-locations (_server args)
  "Handle the lenses' command: ARGS is (URI POSITION LOCATIONS)."
  (eglot-trx-show-locations (nth 2 args) "location"))

(eglot-trx-define-extension typescript/code-lens
  "References and implementations lenses (needs the `code-lens' extension)."
  :servers eglot-trx-typescript--server-names
  :capability '(:codeLensProvider)
  :init-options
  (lambda (server)
    (when (eglot-trx-typescript--server-p server)
      `(:codeLensShowLocationsCommandName
        ,eglot-trx-typescript--show-locations-command)))
  :workspace-configuration #'eglot-trx-typescript--code-lens-configuration
  :setup (lambda ()
           (eglot-trx-add-client-command
            eglot-trx-typescript--show-locations-command
            #'eglot-trx-typescript--show-locations))
  :teardown (lambda ()
              (eglot-trx-remove-client-command
               eglot-trx-typescript--show-locations-command)))

;;;; typescript/inlay-hints

(defcustom eglot-trx-typescript-inlay-hints
  '(parameter-names parameter-types variable-types property-types
                    return-types enum-values)
  "Which inlay hints the server offers.
A list of:
  `parameter-names'          names of parameters, at arguments
  `literal-parameter-names'  the same, only at literal arguments
  `parameter-types'          types of untyped parameters, such as
                             those of callbacks
  `variable-types'           types of variables without one
  `property-types'           types of properties without one
  `return-types'             return types of functions without one
  `enum-values'              values of enum members
Used with the `typescript/inlay-hints' extension; Eglot shows the
hints with `eglot-inlay-hints-mode'.  Setting this with Customize or
`setopt' updates running servers."
  :type '(set (const :tag "Names of parameters" parameter-names)
              (const :tag "Names of parameters, at literals only"
                     literal-parameter-names)
              (const :tag "Types of untyped parameters" parameter-types)
              (const :tag "Types of variables" variable-types)
              (const :tag "Types of properties" property-types)
              (const :tag "Return types of functions" return-types)
              (const :tag "Values of enum members" enum-values))
  :set #'eglot-trx-typescript--set-and-signal
  :group 'eglot-trx-typescript)

(defun eglot-trx-typescript--inlay-hints-configuration (_server)
  "Return the workspace configuration enabling the server's inlay hints."
  (let ((hints eglot-trx-typescript-inlay-hints))
    (cl-flet ((enabled (name)
                `(:enabled ,(eglot-trx-typescript--bool (memq name hints)))))
      `(:js/ts
        (:inlayHints
         (:parameterNames
          (:enabled ,(cond ((memq 'parameter-names hints) "all")
                           ((memq 'literal-parameter-names hints) "literals")
                           (t "none")))
          :parameterTypes ,(enabled 'parameter-types)
          :variableTypes ,(enabled 'variable-types)
          :propertyDeclarationTypes ,(enabled 'property-types)
          :functionLikeReturnTypes ,(enabled 'return-types)
          :enumMemberValues ,(enabled 'enum-values)))))))

(eglot-trx-define-extension typescript/inlay-hints
  "Turn on the server's inlay hints (see `eglot-trx-typescript-inlay-hints')."
  :servers eglot-trx-typescript--server-names
  :capability '(:inlayHintProvider)
  :workspace-configuration #'eglot-trx-typescript--inlay-hints-configuration)

;;;; typescript/format-settings

(defun eglot-trx-typescript--format-buffer (server)
  "Return the buffer whose indentation SERVER should use.
The current buffer if SERVER manages it, else one SERVER manages."
  (if (and (eglot-managed-p) (eq (eglot-current-server) server))
      (current-buffer)
    (car (eglot--managed-buffers server))))

(defun eglot-trx-typescript--format-configuration (server)
  "Return the editor settings for SERVER: the indentation of its buffers.
The server applies them to the code it generates (code actions,
completions with edits), for all files."
  (when-let* ((buffer (eglot-trx-typescript--format-buffer server)))
    `(:editor ,(eglot-trx-formatting-options buffer))))

(defun eglot-trx-typescript--format-advice (orig &rest args)
  "Call ORIG, `eglot-format', with ARGS, sending the indentation step.
Eglot sends `tab-width' as the FormattingOptions' tabSize, which the
server uses as the indentation step."
  (if (eglot-trx-active-p 'typescript/format-settings)
      (let ((tab-width (eglot-trx-indent-offset)))
        (apply orig args))
    (apply orig args)))

(eglot-trx-define-extension typescript/format-settings
  "Tell the server the buffer's indentation, for formatting and code actions."
  :servers eglot-trx-typescript--server-names
  :workspace-configuration #'eglot-trx-typescript--format-configuration
  :setup (lambda ()
           (advice-add 'eglot-format :around
                       #'eglot-trx-typescript--format-advice))
  :teardown (lambda ()
              (advice-remove 'eglot-format
                             #'eglot-trx-typescript--format-advice)))

;;;; typescript/auto-close-tags

(defun eglot-trx-typescript--unescape-snippet (text)
  "Return the snippet TEXT, which has no fields, as plain text."
  (replace-regexp-in-string "\\\\\\(.\\)" "\\1" text t))

(defun eglot-trx-typescript--auto-insert (res)
  "Apply RES, a textDocument/_vs_onAutoInsert result.
Point stays where it is, so the inserted closing tag follows it."
  (let* ((edit (plist-get res :_vs_textEdit))
         (text (plist-get edit :newText))
         (snippet (eql 2 (plist-get res :_vs_textEditFormat)))
         (region (save-excursion
                   (save-restriction
                     (widen)
                     (eglot-trx-range-region (eglot-trx-line-starts)
                                             (plist-get edit :range))))))
    (cond ((and snippet (not (string-prefix-p "$0" text))
                (eglot--snippet-expansion-fn))
           (funcall (eglot--snippet-expansion-fn) text
                    (car region) (cdr region)))
          (t
           (save-excursion
             (goto-char (car region))
             (delete-region (car region) (cdr region))
             (insert (if snippet
                         (eglot-trx-typescript--unescape-snippet
                          (string-remove-prefix "$0" text))
                       text)))))))

(defun eglot-trx-typescript--jsx-possible-p ()
  "Non-nil if the current buffer may contain JSX.
Not in .ts, .mts or .cts files, where `>' never ends a tag."
  (not (and buffer-file-name
            (string-match-p "\\.[cm]?ts\\'" buffer-file-name))))

(defun eglot-trx-typescript--post-self-insert ()
  "Ask the server what to insert after the character just typed.
After the `>' of a JSX opening tag, it is the closing tag."
  (when-let* (((characterp last-command-event))
              (ch (string last-command-event))
              ((member ch (append (eglot-server-capable
                                   :_vs_onAutoInsertProvider
                                   :_vs_triggerCharacters)
                                  nil)))
              ((eglot-trx-typescript--jsx-possible-p))
              ;; Not an arrow, the commonest `>'.
              ((not (memq (char-before (1- (point))) '(?= ?-))))
              (server (eglot-current-server)))
    (eglot--signal-textDocument/didChange)
    (let ((buffer (current-buffer))
          (tick (buffer-chars-modified-tick))
          (pos (point)))
      (jsonrpc-async-request
       server :textDocument/_vs_onAutoInsert
       `(:_vs_textDocument ,(eglot--TextDocumentIdentifier)
         :_vs_position ,(eglot--pos-to-lsp-position)
         :_vs_ch ,ch)
       :success-fn
       (lambda (res)
         (when (and res (buffer-live-p buffer))
           (with-current-buffer buffer
             ;; Only if nothing changed meanwhile.
             (when (and (= tick (buffer-chars-modified-tick))
                        (= pos (point)))
               (eglot-trx-typescript--auto-insert res)))))
       :error-fn #'ignore
       :timeout-fn #'ignore))))

(eglot-trx-define-extension typescript/auto-close-tags
  "Insert the closing tag of a JSX element when typing its opening tag."
  :servers eglot-trx-typescript--server-names
  :capability '(:_vs_onAutoInsertProvider)
  :enable (lambda ()
            (add-hook 'post-self-insert-hook
                      #'eglot-trx-typescript--post-self-insert 90 t))
  :disable (lambda ()
             (remove-hook 'post-self-insert-hook
                          #'eglot-trx-typescript--post-self-insert t)))

;;;; Keymap

(defvar-keymap eglot-trx-typescript-command-map
  :doc "Keymap for eglot-trx's TypeScript commands.
Not bound by default; e.g.
  (keymap-set eglot-trx-command-map \"T\" \\='eglot-trx-typescript-command-map)"
  "o" #'eglot-trx-typescript-organize-imports
  "s" #'eglot-trx-typescript-sort-imports
  "u" #'eglot-trx-typescript-remove-unused-imports
  "f" #'eglot-trx-typescript-fix-all
  "d" #'eglot-trx-typescript-find-source-definition
  "c" #'eglot-trx-typescript-visit-tsconfig)
(fset 'eglot-trx-typescript-command-map eglot-trx-typescript-command-map)

(provide 'eglot-trx-typescript)
;;; eglot-trx-typescript.el ends here
