;;; eglot-trx-docview-javascript.el --- JavaScript and TypeScript documentation for the documentation view  -*- lexical-binding: t; -*-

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

;; JavaScript and TypeScript support for the documentation view, with
;; any language server (TypeScript 7's `tsc --lsp',
;; typescript-language-server...).
;;
;; In JavaScript and TypeScript buffers, the subject of the
;; documentation view gets qualified names from the dotted expression
;; at point, with the bindings of imports and requires resolved
;; (\"fs.readFileSync\" after \"import * as fs from \\='node:fs\\='\"),
;; and, from the location of the definition:
;;
;; - for a definition in node_modules, the package's :npm-package,
;;   :npm-package-version and :npm-package-directory, read from its
;;   package.json.  Declarations of @types/foo are attributed to foo;
;;   with TypeScript 7's server, through the JavaScript source it
;;   finds (custom/textDocument/sourceDefinition).
;; - for a definition in TypeScript's lib files, :js-builtin, the
;;   ECMAScript built-in or Web API (\"Array.prototype.map\",
;;   \"Document.querySelector\").
;; - for a Node.js built-in module (@types/node, or an import of
;;   \"node:fs\", \"path\"...), :node-module and :node-path.
;;
;; Sources:
;;
;; - `npm' shows the package's summary, links and README, from its
;;   copy in node_modules, or else from the npm registry.
;; - `mdn' shows the MDN page of a built-in or Web API.
;; - `nodejs' shows the documentation of a Node.js API from nodejs.org.
;;
;; DevDocs' javascript, dom and node documents are made from the same
;; pages: when the `devdocs' section documents the symbol, `mdn' and
;; `nodejs' stay empty (see `eglot-trx-docview-javascript-prefer-devdocs').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'dom)
(require 'xml)
(require 'js)
(require 'eglot)
(require 'eglot-trx)
(require 'eglot-trx-docview)
(require 'eglot-trx-docview-devdocs)

(defcustom eglot-trx-docview-npm-readme t
  "Whether the `npm' section includes the package's README.
The README can be long.  It is only shown from the package's copy in
node_modules: the registry has it only in the full package document,
which can weigh megabytes."
  :type 'boolean
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-mdn-locale "en-US"
  "The locale of the MDN pages the `mdn' source shows, such as \"fr\"."
  :type 'string
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-mdn-examples nil
  "Whether the `mdn' section includes the page's examples."
  :type 'boolean
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-javascript-prefer-devdocs t
  "Whether DevDocs supersedes the `mdn' and `nodejs' sections.
If non-nil, and the `devdocs' source of the buffer documents the symbol
\(an installed javascript, dom or node document has it), these
sections stay empty: they would show the same pages, fetched from the
network."
  :type 'boolean
  :group 'eglot-trx-docview)

(defun eglot-trx-docview-javascript--buffer-p ()
  "Non-nil if the current buffer is a JavaScript or TypeScript buffer."
  (derived-mode-p 'js-base-mode 'js-mode 'js-ts-mode
                  'typescript-ts-base-mode 'typescript-mode))

;;;; Bindings

(defconst eglot-trx-docview-javascript--ws "[ \t\r\n]"
  "Regexp matching a whitespace character, newlines included.")

(defconst eglot-trx-docview-javascript--ident "[[:alpha:]_$][[:alnum:]_$]*"
  "Regexp matching a JavaScript identifier.")

(defun eglot-trx-docview-javascript--named (text module separator)
  "Return the bindings of the named specifiers TEXT of MODULE.
TEXT is the inside of braces: \"a, b as c, type d\" for imports, where
SEPARATOR is \"as\", or \"a, b: c\" for destructuring, where it is
\":\".  The value is an alist (LOCAL MODULE . NAME)."
  (cl-loop
   for spec in (split-string text "," t "[ \t\r\n]+")
   for clean = (replace-regexp-in-string
                "\\`type[ \t\r\n]+" ""
                (replace-regexp-in-string "[ \t\r\n]*=.*\\'" "" spec))
   for parts = (split-string clean (if (equal separator ":")
                                       "[ \t\r\n]*:[ \t\r\n]*"
                                     "[ \t\r\n]+as[ \t\r\n]+")
                             t)
   for name = (car parts)
   for local = (car (last parts))
   when (and name (string-match-p
                   (concat "\\`" eglot-trx-docview-javascript--ident "\\'")
                   local))
   collect (cons local (cons module name))))

(defun eglot-trx-docview-javascript--clause (clause module)
  "Return the bindings of the import CLAUSE of MODULE.
CLAUSE is what is between \"import\" and \"from\"."
  (let ((bindings nil)
        (clause (string-trim clause)))
    (when (string-match "{\\([^}]*\\)}" clause)
      (setq bindings (eglot-trx-docview-javascript--named
                      (match-string 1 clause) module "as")))
    (when (string-match (concat "\\*" eglot-trx-docview-javascript--ws
                                "*as" eglot-trx-docview-javascript--ws "+\\("
                                eglot-trx-docview-javascript--ident "\\)")
                        clause)
      (push (list (match-string 1 clause) module) bindings))
    ;; The default import: an identifier first.
    (when (string-match (concat "\\`\\(" eglot-trx-docview-javascript--ident
                                "\\)" eglot-trx-docview-javascript--ws "*\\(?:,\\|\\'\\)")
                        clause)
      (push (list (match-string 1 clause) module) bindings))
    bindings))

(defun eglot-trx-docview-javascript-bindings ()
  "Return the bindings the buffer imports: an alist (LOCAL MODULE . NAME).
NAME is the name of the binding in MODULE, or nil for the module
itself, as with \"import * as fs from \\='fs\\='\", a default import,
or \"const fs = require(\\='fs\\=')\"."
  (let ((ws eglot-trx-docview-javascript--ws)
        (id eglot-trx-docview-javascript--ident)
        (bindings nil))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (while (re-search-forward
                (concat "\\_<import" ws "+\\(?:type" ws "+\\)?"
                        "\\([^;\"'`()]*?\\)" ws "*from" ws "*[\"']\\([^\"']+\\)[\"']")
                nil t)
          (setq bindings (nconc (eglot-trx-docview-javascript--clause
                                 (match-string-no-properties 1)
                                 (match-string-no-properties 2))
                                bindings)))
        (goto-char (point-min))
        (while (re-search-forward
                (concat "\\_<\\(?:\\(?:const\\|let\\|var\\)\\|import\\)" ws "+"
                        "\\(" id "\\|{[^}]*}\\)" ws "*=" ws "*"
                        "require" ws "*(" ws "*[\"']\\([^\"']+\\)[\"']" ws "*)"
                        "\\(?:\\." "\\(" id "\\)\\)?")
                nil t)
          (let ((target (match-string-no-properties 1))
                (module (match-string-no-properties 2))
                (member (match-string-no-properties 3)))
            (setq bindings
                  (nconc (if (string-prefix-p "{" target)
                             (eglot-trx-docview-javascript--named
                              (substring target 1 -1) module ":")
                           (list (cons target (cons module member))))
                         bindings))))))
    bindings))

(defun eglot-trx-docview-javascript-dotted-at-point ()
  "Return the dotted name ending with the identifier at point, or nil.
For point on \"readFileSync\" in \"fs.readFileSync(...)\",
\"fs.readFileSync\"."
  (save-excursion
    (when (or (looking-at-p "[[:alnum:]_$]")
              (and (char-before)
                   (string-match-p "[[:alnum:]_$]" (string (char-before)))))
      (skip-chars-forward "[:alnum:]_$")
      (let ((end (point)))
        (skip-chars-backward "[:alnum:]_$.")
        (skip-chars-forward ".")
        (let ((name (buffer-substring-no-properties (point) end)))
          (and (string-match-p (concat "\\`" eglot-trx-docview-javascript--ident
                                       "\\(?:\\." eglot-trx-docview-javascript--ident
                                       "\\)*\\'")
                               name)
               name))))))

(defun eglot-trx-docview-javascript-resolve (dotted bindings)
  "Return (MODULE . PATH) for the name DOTTED per BINDINGS, or nil.
PATH is the dotted path of the name in MODULE, or nil for MODULE
itself.  \"j\" after \"import { join as j } from \\='path\\='\" is
\(\"path\" . \"join\")."
  (let* ((parts (split-string dotted "\\."))
         (binding (cdr (assoc (car parts) bindings))))
    (when binding
      (let ((path (delq nil (cons (cdr binding) (cdr parts)))))
        (cons (car binding) (and path (string-join path ".")))))))

;;;; Packages

(defconst eglot-trx-docview-javascript-node-modules
  '("assert" "assert/strict" "async_hooks" "buffer" "child_process" "cluster"
    "console" "constants" "crypto" "dgram" "diagnostics_channel" "dns"
    "dns/promises" "domain" "events" "fs" "fs/promises" "http" "http2" "https"
    "inspector" "inspector/promises" "module" "net" "os" "path" "path/posix"
    "path/win32" "perf_hooks" "process" "punycode" "querystring" "readline"
    "readline/promises" "repl" "sea" "sqlite" "stream" "stream/consumers"
    "stream/promises" "stream/web" "string_decoder" "sys" "test"
    "test/reporters" "timers" "timers/promises" "tls" "trace_events" "tty"
    "url" "util" "util/types" "v8" "vm" "wasi" "worker_threads" "zlib")
  "The built-in modules of Node.js, without the \"node:\" prefix.")

(defun eglot-trx-docview-javascript-node-module (specifier)
  "Return the Node.js built-in module SPECIFIER designates, or nil.
\"node:fs\" and \"fs\" designate \"fs\"."
  (let ((name (string-remove-prefix "node:" specifier)))
    (and (or (string-prefix-p "node:" specifier)
             (member name eglot-trx-docview-javascript-node-modules))
         name)))

(defun eglot-trx-docview-javascript-package-name (specifier)
  "Return the npm package of the bare module SPECIFIER, or nil.
\"lodash/fp\" is in \"lodash\", \"@org/pkg/sub\" in \"@org/pkg\";
relative specifiers and Node.js built-ins are in none."
  (when (and (not (string-match-p "\\`\\(?:\\.\\|/\\|[a-z]+:\\)" specifier))
             (not (eglot-trx-docview-javascript-node-module specifier))
             (string-match "\\`\\(\\(?:@[^/]+/\\)?[^/]+\\)" specifier))
    (match-string 1 specifier)))

(defun eglot-trx-docview-javascript-split-node-modules (file)
  "Split FILE in a node_modules directory into (DIR PACKAGE . PATH), or nil.
DIR is the package's directory, PACKAGE its name (\"@org/pkg\" for a
scoped package) and PATH the name of FILE relative to DIR.  With
nested node_modules (pnpm's, for one), the innermost package counts."
  (when (string-match (concat "\\`\\(.*/node_modules/\\)"
                              "\\(\\(?:@[^/]+/\\)?[^/.@][^/]*\\)/\\(.+\\)\\'")
                      file)
    (let ((root (match-string 1 file))
          (package (match-string 2 file))
          (path (match-string 3 file)))
      (cons (concat root package) (cons package path)))))

(defun eglot-trx-docview-javascript-types-target (package)
  "Return the package that the types-only PACKAGE describes, or nil.
\"@types/foo\" describes \"foo\", \"@types/org__pkg\" \"@org/pkg\"
and \"@types/node\" Node.js itself, for which this returns nil."
  (when (string-match "\\`@types/\\(.+\\)\\'" package)
    (let ((name (match-string 1 package)))
      (cond ((equal name "node") nil)
            ((string-match "\\`\\([^_]+\\)__\\(.+\\)\\'" name)
             (format "@%s/%s" (match-string 1 name) (match-string 2 name)))
            (t name)))))

(defun eglot-trx-docview-javascript-package-json (dir)
  "Return the package.json of the package directory DIR as a plist, or nil."
  (let ((file (expand-file-name "package.json" dir)))
    (when (file-readable-p file)
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents file)
          (json-parse-buffer :object-type 'plist :null-object nil
                             :false-object nil))))))

(defun eglot-trx-docview-javascript--find-package (name from)
  "Return the directory of the installed package NAME, or nil.
It is looked for in the node_modules of FROM, a directory, and of
its parents, as Node.js resolves packages."
  (when from
    (when-let* ((root (locate-dominating-file
                       from
                       (lambda (dir)
                         (file-readable-p
                          (expand-file-name
                           (concat "node_modules/" name "/package.json")
                           dir))))))
      (expand-file-name (concat "node_modules/" name) root))))

;;;; TypeScript's lib files

(defun eglot-trx-docview-javascript-lib-kind (uri)
  "Return `dom' or `javascript' if URI is one of TypeScript's lib files.
Lib files, such as lib.es2015.promise.d.ts and lib.dom.d.ts, declare
the ECMAScript built-ins (`javascript') and the Web APIs (`dom').
Return nil for other files."
  (let* ((file (if (string-prefix-p "file:" uri) (eglot-uri-to-path uri) uri))
         (base (file-name-nondirectory file)))
    (when (string-match "\\`lib\\.\\(.+\\)\\.d\\.ts\\'" base)
      (let ((lib (match-string 1 base)))
        (when (or (not (string-prefix-p "file:" uri))
                  (file-exists-p (expand-file-name "lib.es5.d.ts"
                                                   (file-name-directory file))))
          (if (string-match-p "\\`\\(?:dom\\|webworker\\|scripthost\\)" lib)
              'dom
            'javascript))))))

(defconst eglot-trx-docview-javascript--declaration-re
  (concat "\\(?:\\_<\\(?:interface\\|class\\|namespace\\|module\\|enum\\)[ \t]+"
          "\\([[:alnum:]_$.]+\\)"
          "\\|\\_<\\(?:var\\|let\\|const\\)[ \t]+\\([[:alnum:]_$]+\\)[ \t]*:\\)")
  "Regexp matching what opens a declaration's braces, with its name.")

(defconst eglot-trx-docview-javascript--lib-buffers-max 4
  "The number of declaration files kept in buffers.")

(defvar eglot-trx-docview-javascript--lib-buffers nil
  "Buffers of the declaration files read, most recently used first.")

(defvar-local eglot-trx-docview-javascript--lib-mtime nil
  "Modification time of the declaration file when this buffer read it.")

(defvar-local eglot-trx-docview-javascript--lib-declarations nil
  "Hash table of what was found at (LINE . CHARACTER) of this buffer.")

(defvar-local eglot-trx-docview-javascript--lib-globals nil
  "Hash table of the types of the global variables of this buffer, or nil.
Made on first use, from the \"declare var NAME: TYPE;\" lines.")

(defun eglot-trx-docview-javascript--lib-buffer (file)
  "Return a buffer with the contents of the declaration file FILE, or nil.
Return nil if FILE cannot be read.  The buffer is kept, read-only,
with the syntax table of `js-mode' so that `syntax-ppss' caches what
it parses, and read again when FILE changes.  Only the latest
`eglot-trx-docview-javascript--lib-buffers-max' buffers are kept."
  (when (file-readable-p file)
    (let* ((file (expand-file-name file))
           (mtime (file-attribute-modification-time (file-attributes file)))
           (buffer (get-buffer-create
                    (format " *eglot-trx-js-lib: %s*" file) t)))
      (with-current-buffer buffer
        (unless (equal mtime eglot-trx-docview-javascript--lib-mtime)
          (let ((inhibit-read-only t))
            (set-syntax-table js-mode-syntax-table)
            (erase-buffer)
            (insert-file-contents file)
            (syntax-ppss-flush-cache (point-min))
            (setq buffer-read-only t
                  eglot-trx-docview-javascript--lib-mtime mtime
                  eglot-trx-docview-javascript--lib-declarations
                  (make-hash-table :test #'equal)
                  eglot-trx-docview-javascript--lib-globals nil))))
      (setq eglot-trx-docview-javascript--lib-buffers
            (cons buffer
                  (delq buffer (cl-remove-if-not
                                #'buffer-live-p
                                eglot-trx-docview-javascript--lib-buffers))))
      (dolist (old (nthcdr eglot-trx-docview-javascript--lib-buffers-max
                           eglot-trx-docview-javascript--lib-buffers))
        (kill-buffer old))
      (setq eglot-trx-docview-javascript--lib-buffers
            (take eglot-trx-docview-javascript--lib-buffers-max
                  eglot-trx-docview-javascript--lib-buffers))
      buffer)))

(defun eglot-trx-docview-javascript-declaration (file line character)
  "Return what the declaration file FILE declares at LINE and CHARACTER.
LINE and CHARACTER are 0-based, at the declared name.  The value is
\(OWNERS . NAME): NAME is the name declared and OWNERS the names of
the enclosing interfaces, classes, namespaces and typed variables,
outermost first, such as ((\"Intl\" \"DateTimeFormat\") . \"format\").
Return nil if FILE cannot be read."
  (when-let* ((buffer (eglot-trx-docview-javascript--lib-buffer file)))
    (with-current-buffer buffer
      (let ((key (cons line character)))
        (pcase (gethash key eglot-trx-docview-javascript--lib-declarations
                        'unknown)
          ('unknown
           (puthash key (eglot-trx-docview-javascript--declaration-at
                         line character)
                    eglot-trx-docview-javascript--lib-declarations))
          (found found))))))

(defun eglot-trx-docview-javascript--declaration-at (line character)
  "Return what the current buffer declares at LINE and CHARACTER.
See `eglot-trx-docview-javascript-declaration'."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (forward-line line)
      (forward-char (min character (- (line-end-position) (point))))
      (when (looking-at eglot-trx-docview-javascript--ident)
        (let ((name (match-string-no-properties 0))
              (owners nil))
          (dolist (open (nth 9 (syntax-ppss)))
            (when (eq (char-after open) ?{)
              (let ((head (buffer-substring-no-properties
                           (save-excursion (goto-char open)
                                           (line-beginning-position))
                           open)))
                (when (string-match eglot-trx-docview-javascript--declaration-re
                                    head)
                  (setq owners
                        (append owners
                                (split-string (or (match-string 1 head)
                                                  (match-string 2 head))
                                              "\\." t)))))))
          (cons owners name))))))

(defun eglot-trx-docview-javascript--hover-text (hover)
  "Return the text of HOVER's contents, a string."
  (let ((contents (plist-get hover :contents)))
    (cond ((stringp contents) contents)
          ((and (listp contents) (plist-get contents :value)))
          ((vectorp contents)
           (mapconcat (lambda (c) (if (stringp c) c (or (plist-get c :value) "")))
                      contents "\n"))
          (t ""))))

(defun eglot-trx-docview-javascript-hover-declaration (text)
  "Return (OWNERS . NAME) for the member declared by hover TEXT, or nil.
TEXT starts with a signature such as \"(method) Array<number>.map<U>(...)\"."
  (when (string-match (concat "\\`\\(?:[ \t\n]*```[a-z]*\n\\)?[ \t\n]*"
                              "(\\(?:method\\|property\\))[ \t]+")
                      text)
    (let ((rest (car (split-string (substring text (match-end 0)) "\n"))))
      ;; Remove type arguments, innermost first.
      (while (string-match "<[^<>]*>" rest)
        (setq rest (replace-match "" t t rest)))
      (when (string-match "\\`[[:alnum:]_$.]+" rest)
        (let ((parts (split-string (match-string 0 rest) "\\." t)))
          (cons (butlast parts) (car (last parts))))))))

(defconst eglot-trx-docview-javascript--namespaces
  '("Math" "JSON" "Reflect" "Atomics" "Intl" "Console" "WebAssembly" "CSS")
  "Built-in objects that are namespaces: their members are not on a prototype.")

(defconst eglot-trx-docview-javascript--aliases
  '(("ReadonlyArray" . "Array") ("ReadonlyMap" . "Map") ("ReadonlySet" . "Set"))
  "Lib interfaces documented under another name.")

(defconst eglot-trx-docview-javascript--mixins
  '(("ParentNode" . "Element") ("ChildNode" . "Element")
    ("NonDocumentTypeChildNode" . "Element") ("InnerHTML" . "Element")
    ("Slottable" . "Element") ("ARIAMixin" . "Element")
    ("ElementCSSInlineStyle" . "HTMLElement")
    ("HTMLOrSVGElement" . "HTMLElement")
    ("NonElementParentNode" . "Document")
    ("DocumentOrShadowRoot" . "Document")
    ("WindowOrWorkerGlobalScope" . "Window")
    ("GlobalEventHandlers" . "Element")
    ("WindowEventHandlers" . "Window")
    ("AnimationFrameProvider" . "Window"))
  "Web API mixins, which MDN documents under an interface that includes them.")

(defun eglot-trx-docview-javascript--receiver-type (file receiver)
  "Return the type of the global variable RECEIVER declared in FILE, or nil.
Such as \"Document\" for \"document\", in lib.dom.d.ts."
  (when-let* ((buffer (and receiver
                           (eglot-trx-docview-javascript--lib-buffer file))))
    (with-current-buffer buffer
      (unless eglot-trx-docview-javascript--lib-globals
        (let ((globals (make-hash-table :test #'equal)))
          (save-excursion
            (save-restriction
              (widen)
              (goto-char (point-max))
              ;; Backwards, so that the first declaration wins.
              (while (re-search-backward
                      "^declare var \\([[:alnum:]_$]+\\): \\([[:alnum:]_$]+\\);"
                      nil t)
                (puthash (match-string-no-properties 1)
                         (match-string-no-properties 2)
                         globals))))
          (setq eglot-trx-docview-javascript--lib-globals globals)))
      (gethash receiver eglot-trx-docview-javascript--lib-globals))))

(defun eglot-trx-docview-javascript-builtin (kind declaration &optional receiver)
  "Return the built-in that DECLARATION of a lib file of KIND declares.
KIND is `javascript' or `dom'.  DECLARATION is (OWNERS . NAME), as
returned by `eglot-trx-docview-javascript-declaration'.  RECEIVER, if
non-nil, is the type of the object the member is accessed on, used for
members of mixins.  The value is a plist:

  :kind     KIND
  :owners   the list of names of the object, such as (\"Array\"), or
            nil for a global
  :name     the member's name, or the global's
  :static   non-nil for a member of the constructor or of a namespace
  :qualified  the conventional name, such as \"Array.prototype.map\",
            \"Promise.resolve\", \"Document.querySelector\"
  :path     the path of the MDN page under its reference root."
  (pcase-let* ((`(,owners . ,name) declaration)
               (static nil))
    (when owners
      (let ((last (car (last owners))))
        (when (and (string-suffix-p "Constructor" last)
                   (> (length last) (length "Constructor")))
          (setq last (string-remove-suffix "Constructor" last)
                static t))
        (setq last (or (cdr (assoc last eglot-trx-docview-javascript--aliases))
                       last))
        (when (and (eq kind 'dom)
                   (assoc last eglot-trx-docview-javascript--mixins))
          (setq last (or receiver
                         (cdr (assoc last eglot-trx-docview-javascript--mixins)))))
        (setq owners (append (butlast owners) (list last)))
        (when (member last eglot-trx-docview-javascript--namespaces)
          (setq static t))))
    ;; A global's interface or constructor: the global itself.
    (when (and (null owners) (string-suffix-p "Constructor" name)
               (> (length name) (length "Constructor")))
      (setq name (string-remove-suffix "Constructor" name)))
    (let* ((owners (if (and (null owners) (eq kind 'dom)
                            (string-match-p "\\`[a-z]" name))
                       ;; Global functions and variables of the Web,
                       ;; such as fetch and document, are the window's.
                       '("Window")
                     owners))
           (qualified
            (string-join
             (append owners
                     (and owners (eq kind 'javascript) (not static)
                          '("prototype"))
                     (list name))
             "."))
           (path (string-join (append owners (list name)) "/")))
      (list :kind kind :owners owners :name name :static static
            :qualified qualified :path path))))

;;;; Node.js

(defun eglot-trx-docview-javascript-node-name (module)
  "Return the conventional name of the Node.js built-in MODULE's object.
\"fs\" is \"fs\", \"fs/promises\" \"fsPromises\" and \"path/posix\"
\"path.posix\"."
  (if (string-match "\\`\\([^/]+\\)/promises\\'" module)
      (concat (match-string 1 module) "Promises")
    (string-replace "/" "." module)))

(defun eglot-trx-docview-javascript--types-node-module (path)
  "Return the Node.js module that PATH in @types/node declares, or nil."
  (let ((module (replace-regexp-in-string
                 "\\`ts[0-9.]+/" ""
                 (string-remove-suffix ".d.ts" path))))
    (cond ((member module eglot-trx-docview-javascript-node-modules) module)
          ((equal module "buffer.buffer") "buffer"))))

(defun eglot-trx-docview-javascript--node-path (module resolved dotted declaration)
  "Return the path of a name in the Node.js built-in MODULE, or nil.
RESOLVED is the name resolved by the imports, (MODULE . PATH), or nil;
DOTTED the dotted name at point; DECLARATION the (OWNERS . NAME) of
its declaration in @types/node, or nil."
  (let ((parts (and dotted (split-string dotted "\\."))))
    (cond
     ((and resolved
           (equal (eglot-trx-docview-javascript-node-module (car resolved))
                  module))
      (cdr resolved))
     ;; Globals named like their module: process.cwd, console.log.
     ((and (cdr parts)
           (equal (car parts) (eglot-trx-docview-javascript-node-name module)))
      (string-join (cdr parts) "."))
     (declaration
      (let ((owners (cl-remove-if (lambda (o) (member o '("NodeJS" "global")))
                                  (car declaration))))
        (string-join
         (append (mapcar (lambda (o)
                           (if (and (string-suffix-p "Constructor" o)
                                    (> (length o) (length "Constructor")))
                               (string-remove-suffix "Constructor" o)
                             o))
                         owners)
                 (list (cdr declaration)))
         "."))))))

;;;; Subject

(defun eglot-trx-docview-javascript--context ()
  "Return what the subject needs from the buffer at point, a plist."
  (let* ((dotted (eglot-trx-docview-javascript-dotted-at-point))
         (bindings (eglot-trx-docview-javascript-bindings)))
    (list :dotted dotted
          :resolved (and dotted
                         (eglot-trx-docview-javascript-resolve dotted bindings))
          :directory default-directory)))

(defun eglot-trx-docview-javascript--location-file (location)
  "Return the file of LOCATION, or nil if it is not a file."
  (let ((uri (plist-get location :uri)))
    (and (stringp uri) (string-prefix-p "file:" uri)
         (eglot-uri-to-path uri))))

(defun eglot-trx-docview-javascript--types-definition (subject)
  "Return the first definition of SUBJECT in a non-Node @types package."
  (cl-find-if (lambda (location)
                (when-let* ((file (eglot-trx-docview-javascript--location-file
                                   location))
                            (split (eglot-trx-docview-javascript-split-node-modules
                                    file)))
                  (eglot-trx-docview-javascript-types-target (cadr split))))
              (plist-get subject :definitions)))

(defun eglot-trx-docview-javascript--add-package (subject dir name)
  "Return SUBJECT with the package NAME, installed in DIR (or nil), added."
  (let ((json (and dir (eglot-trx-docview-javascript-package-json dir))))
    (setq subject (plist-put subject :npm-package
                             (or (plist-get json :name) name)))
    (setq subject (plist-put subject :npm-package-version
                             (plist-get json :version)))
    (plist-put subject :npm-package-directory (and json dir))))

(defun eglot-trx-docview-javascript--package (subject context sources)
  "Return SUBJECT with its npm package added, if any.
CONTEXT is from `eglot-trx-docview-javascript--context'; SOURCES are
the locations of the JavaScript source of the definition, if known."
  (let* ((files (cl-loop for location in (plist-get subject :definitions)
                         for file = (eglot-trx-docview-javascript--location-file
                                     location)
                         ;; Not TypeScript's own lib files, which may be in
                         ;; node_modules/typescript.
                         when (and file (not (eglot-trx-docview-javascript-lib-kind
                                              (plist-get location :uri))))
                         collect file))
         (split (cl-some #'eglot-trx-docview-javascript-split-node-modules files))
         (source (cl-some (lambda (location)
                            (when-let* ((file (eglot-trx-docview-javascript--location-file
                                               location))
                                        (s (eglot-trx-docview-javascript-split-node-modules
                                            file)))
                              (and (not (string-prefix-p "@types/" (cadr s))) s)))
                          sources))
         (resolved (plist-get context :resolved)))
    (cond
     ((null split)
      ;; No definition in node_modules: maybe an import of a package
      ;; without declarations.
      (if-let* ((name (and resolved (eglot-trx-docview-javascript-package-name
                                     (car resolved)))))
          (eglot-trx-docview-javascript--add-package
           subject (eglot-trx-docview-javascript--find-package
                    name (plist-get context :directory))
           name)
        subject))
     ((equal (cadr split) "@types/node")
      (let ((json (eglot-trx-docview-javascript-package-json (car split))))
        (when-let* ((version (plist-get json :version))
                    ((string-match "\\`[0-9]+" version)))
          (setq subject (plist-put subject :node-version
                                   (match-string 0 version))))
        subject))
     ((string-prefix-p "@types/" (cadr split))
      (let ((target (eglot-trx-docview-javascript-types-target (cadr split))))
        (setq subject (plist-put subject :npm-types-package (cadr split)))
        (if source
            (eglot-trx-docview-javascript--add-package
             subject (car source) (cadr source))
          (eglot-trx-docview-javascript--add-package
           subject
           (eglot-trx-docview-javascript--find-package
            target (file-name-directory
                    (directory-file-name (file-name-directory (car split)))))
           target))))
     (t (eglot-trx-docview-javascript--add-package
         subject (car split) (cadr split))))))

(defun eglot-trx-docview-javascript--builtin (subject context)
  "Return the :js-builtin plist for SUBJECT's definition, or nil.
CONTEXT is from `eglot-trx-docview-javascript--context'."
  (when-let* ((location (cl-find-if
                         (lambda (l)
                           (eglot-trx-docview-javascript-lib-kind
                            (plist-get l :uri)))
                         (plist-get subject :definitions)))
              (kind (eglot-trx-docview-javascript-lib-kind
                     (plist-get location :uri)))
              (start (plist-get (plist-get location :range) :start))
              (file (eglot-trx-docview-javascript--location-file location))
              (declaration
               (or (and file
                        (eglot-trx-docview-javascript-declaration
                         file (plist-get start :line)
                         (plist-get start :character)))
                   (eglot-trx-docview-javascript-hover-declaration
                    (eglot-trx-docview-javascript--hover-text
                     (plist-get subject :hover))))))
    (let* ((parts (split-string (or (plist-get context :dotted) "") "\\." t))
           (receiver (and (eq kind 'dom) (car declaration)
                          (assoc (car (last (car declaration)))
                                 eglot-trx-docview-javascript--mixins)
                          (cdr parts) file
                          (eglot-trx-docview-javascript--receiver-type
                           file (car (last parts 2))))))
      (eglot-trx-docview-javascript-builtin kind declaration receiver))))

(defun eglot-trx-docview-javascript--node (subject context)
  "Return SUBJECT with the Node.js module and path added, if any.
CONTEXT is from `eglot-trx-docview-javascript--context'."
  (let* ((resolved (plist-get context :resolved))
         (location (cl-find-if
                    (lambda (l)
                      (when-let* ((file (eglot-trx-docview-javascript--location-file l))
                                  (split (eglot-trx-docview-javascript-split-node-modules
                                          file)))
                        (equal (cadr split) "@types/node")))
                    (plist-get subject :definitions)))
         (file (and location
                    (eglot-trx-docview-javascript--location-file location)))
         (module (or (and resolved (eglot-trx-docview-javascript-node-module
                                    (car resolved)))
                     (and file
                          (eglot-trx-docview-javascript--types-node-module
                           (cddr (eglot-trx-docview-javascript-split-node-modules
                                  file)))))))
    (if (not module)
        subject
      (let* ((start (and location
                         (plist-get (plist-get location :range) :start)))
             (declaration (and start
                               (eglot-trx-docview-javascript-declaration
                                file (plist-get start :line)
                                (plist-get start :character))))
             (path (eglot-trx-docview-javascript--node-path
                    module resolved (plist-get context :dotted) declaration)))
        (setq subject (plist-put subject :node-module module))
        (plist-put subject :node-path path)))))

(defun eglot-trx-docview-javascript--enrich (subject context sources)
  "Return SUBJECT with the JavaScript properties and names added.
CONTEXT is from `eglot-trx-docview-javascript--context'; SOURCES are
the locations of the JavaScript source of the definition, if known."
  (let* ((builtin (eglot-trx-docview-javascript--builtin subject context))
         (dotted (plist-get context :dotted))
         (resolved (plist-get context :resolved)))
    (when builtin
      (setq subject (plist-put subject :js-builtin builtin)))
    (setq subject (eglot-trx-docview-javascript--node subject context))
    (setq subject (eglot-trx-docview-javascript--package subject context sources))
    (let* ((module (plist-get subject :node-module))
           (node-path (plist-get subject :node-path)))
      (eglot-trx-docview-add-names
       subject
       (plist-get builtin :qualified)
       (and module
            (if node-path
                (concat (eglot-trx-docview-javascript-node-name module)
                        "." node-path)
              (eglot-trx-docview-javascript-node-name module)))
       (and resolved (not module)
            (eglot-trx-docview-javascript-package-name (car resolved))
            (string-join (delq nil (list (car resolved) (cdr resolved))) "."))
       (and dotted (string-search "." dotted)
            (not (string-prefix-p "this." dotted))
            dotted)))))

(defun eglot-trx-docview-javascript--subject (subject done)
  "Add JavaScript names, built-ins and packages to SUBJECT, then call DONE.
For a declaration in @types, ask the server for the JavaScript source
\(TypeScript 7's custom/textDocument/sourceDefinition), whose package
is the one the declaration describes.  Return a canceller."
  (if (not (eglot-trx-docview-javascript--buffer-p))
      (progn (funcall done subject) nil)
    (let ((context (eglot-trx-docview-javascript--context))
          (server (plist-get subject :server)))
      (if (and server
               (eglot-trx-docview-javascript--types-definition subject)
               (eglot-trx-server-capable server :experimental
                                         :customSourceDefinitionProvider))
          (let ((alive t))
            (eglot-trx-docview-lsp-request
             server :custom/textDocument/sourceDefinition
             (eglot--TextDocumentPositionParams)
             (lambda (result)
               (when alive
                 (setq alive nil)
                 (funcall done (eglot-trx-docview-javascript--enrich
                                subject context
                                (eglot-trx-docview--locations result))))))
            (lambda () (setq alive nil)))
        (funcall done (eglot-trx-docview-javascript--enrich subject context nil))
        nil))))

(add-hook 'eglot-trx-docview-subject-functions
          #'eglot-trx-docview-javascript--subject)

;;;; Helpers for the sources

(defun eglot-trx-docview-javascript--link (label url)
  "Return a button labelled LABEL that browses URL."
  (buttonize label #'browse-url url url))

(defun eglot-trx-docview-javascript--devdocs-covers-p (name)
  "Non-nil if the buffer's `devdocs' section documents NAME.
Only with `eglot-trx-docview-javascript-prefer-devdocs'."
  (and eglot-trx-docview-javascript-prefer-devdocs
       name
       (memq 'devdocs (eglot-trx-docview--buffer-sources))
       (when-let* ((docs (eglot-trx-docview-devdocs--docs)))
         (eglot-trx-docview-devdocs-lookup (list name) docs))))

(defun eglot-trx-docview-javascript--later (fn)
  "Call FN from a timer, in the current buffer at point.
Return a canceller.  Reading DevDocs indexes takes a moment the first
time, which should not delay the request's caller."
  (let ((buffer (current-buffer))
        (pos (point))
        (timer nil))
    (setq timer (run-with-timer
                 0 nil
                 (lambda ()
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (save-excursion
                         (goto-char (min pos (point-max)))
                         (funcall fn)))))))
    (lambda () (cancel-timer timer))))

(defun eglot-trx-docview-javascript--fetch-first (urls done)
  "Fetch the first of URLS that can be fetched, then call DONE.
DONE gets STATUS and (URL . BODY), or the data of the last failure.
A cache miss without network ends the search: DONE gets `ok' and nil.
Return a canceller."
  (let ((cancel nil) (alive t))
    (cl-labels ((try (urls)
                  (setq cancel
                        (eglot-trx-docview-fetch
                         (car urls)
                         (lambda (status body)
                           (when alive
                             (cond ((and (eq status 'ok) body)
                                    (funcall done 'ok (cons (car urls) body)))
                                   ((and (not (eq status 'ok)) (cdr urls))
                                    (try (cdr urls)))
                                   (t (funcall done status body)))))))))
      (try urls))
    (lambda ()
      (setq alive nil)
      (when cancel (funcall cancel)))))

(defun eglot-trx-docview-javascript--json (body)
  "Return the JSON BODY parsed into plists."
  (json-parse-string body :object-type 'plist :null-object nil
                     :false-object nil))

;;;; The `npm' source

(defun eglot-trx-docview-javascript--registry-url (name version)
  "Return the npm registry URL of package NAME at VERSION (or the latest)."
  (format "https://registry.npmjs.org/%s/%s"
          (string-replace "/" "%2f" name)
          (if version (url-hexify-string version) "latest")))

(defun eglot-trx-docview-javascript--readme (dir)
  "Return the README file of the package directory DIR, or nil."
  (let ((case-fold-search t))
    (cl-find-if (lambda (file)
                  (string-match-p
                   "\\`readme\\(?:\\.\\(?:md\\|markdown\\|txt\\)\\)?\\'"
                   (file-name-nondirectory file)))
                (directory-files dir t "\\`[^.]"))))

(defun eglot-trx-docview-javascript--local-package (dir)
  "Return the payload of the `npm' source for the package in DIR, or nil."
  (when-let* ((json (eglot-trx-docview-javascript-package-json dir)))
    (let ((readme (and eglot-trx-docview-npm-readme
                       (eglot-trx-docview-javascript--readme dir))))
      (append (list :local dir
                    :readme (and readme
                                 (with-temp-buffer
                                   (insert-file-contents readme)
                                   (buffer-string)))
                    :readme-file readme)
              json))))

(defun eglot-trx-docview-javascript--npm-request (subject done)
  "Get the package.json of SUBJECT's npm package, then call DONE.
Read it from node_modules if the package is installed, else fetch it
from the registry."
  (let ((name (plist-get subject :npm-package))
        (dir (plist-get subject :npm-package-directory)))
    (cond
     ((null name) (funcall done 'ok nil) nil)
     ((and dir (file-readable-p (expand-file-name "package.json" dir)))
      (funcall done 'ok (eglot-trx-docview-javascript--local-package dir))
      nil)
     (t
      (eglot-trx-docview-fetch
       (eglot-trx-docview-javascript--registry-url
        name (plist-get subject :npm-package-version))
       (lambda (status body)
         (if (not (and (eq status 'ok) body))
             (funcall done status body)
           (condition-case err
               (funcall done 'ok (eglot-trx-docview-javascript--json body))
             (error (funcall done 'error (error-message-string err)))))))))))

(defun eglot-trx-docview-javascript-repository-url (repository)
  "Return the web page of the package.json REPOSITORY field, or nil.
REPOSITORY is a string, such as \"github:user/repo\" or
\"git+https://github.com/user/repo.git\", or a plist with :url and,
for monorepos, :directory."
  (let* ((url (if (stringp repository) repository
                (plist-get repository :url)))
         (directory (and (listp repository) (plist-get repository :directory))))
    (when (and (stringp url) (not (string-empty-p url)))
      (setq url (string-remove-prefix "git+" url))
      (setq url (replace-regexp-in-string "\\.git\\'" "" url))
      (setq url
            (cond
             ((string-match "\\`\\(github\\|gitlab\\|bitbucket\\):\\(.+\\)\\'" url)
              (format "https://%s.%s/%s" (match-string 1 url)
                      (if (equal (match-string 1 url) "bitbucket") "org" "com")
                      (match-string 2 url)))
             ((string-match-p "\\`[[:alnum:]_.-]+/[[:alnum:]_.-]+\\'" url)
              (concat "https://github.com/" url))
             ((string-match "\\`\\(?:git\\|ssh\\)://\\(?:[^@/]+@\\)?\\([^/:]+\\)\\(?::[0-9]+\\)?/\\(.+\\)\\'" url)
              (format "https://%s/%s" (match-string 1 url) (match-string 2 url)))
             ((string-match "\\`[^@/]+@\\([^:]+\\):\\(.+\\)\\'" url)
              (format "https://%s/%s" (match-string 1 url) (match-string 2 url)))
             (t url)))
      (if (and directory (string-match-p "\\`https://github\\.com/" url))
          (concat url "/tree/HEAD/" directory)
        url))))

(defun eglot-trx-docview-javascript--npm-render (package)
  "Render PACKAGE, a package.json plist with :local and :readme added."
  (let* ((name (plist-get package :name))
         (version (plist-get package :version))
         (description (plist-get package :description))
         (homepage (plist-get package :homepage))
         (repository (eglot-trx-docview-javascript-repository-url
                      (plist-get package :repository)))
         (license (plist-get package :license))
         (readme (plist-get package :readme))
         (npm (format "https://www.npmjs.com/package/%s%s" name
                      (if version (concat "/v/" version) ""))))
    (concat
     (propertize (concat name (and version (concat " " version)))
                 'face 'eglot-trx-docview-title)
     (and (stringp description) (not (string-empty-p description))
          (concat " — " description))
     "\n"
     (eglot-trx-docview-javascript--link "npm" npm)
     (and (stringp homepage) (not (equal homepage repository))
          (concat " · " (eglot-trx-docview-javascript--link "Homepage" homepage)))
     (and repository
          (concat " · " (eglot-trx-docview-javascript--link "Repository"
                                                            repository)))
     (propertize (concat "  ("
                         (and (stringp license) (concat license ", "))
                         (if (plist-get package :local) "installed"
                           "from the registry")
                         ")")
                 'face 'eglot-trx-docview-note)
     "\n"
     (when (and eglot-trx-docview-npm-readme (stringp readme)
                (not (string-empty-p (string-trim readme))))
       (concat "\n"
               (if (string-suffix-p ".txt" (downcase (or (plist-get package
                                                                   :readme-file)
                                                         "")))
                   readme
                 (eglot-trx-docview-render-markdown readme)))))))

(eglot-trx-docview-define-source
 'npm
 :title "npm"
 :order 40
 :delay 0.3
 :request #'eglot-trx-docview-javascript--npm-request
 :key (lambda (package)
        (list (plist-get package :name) (plist-get package :version)
              (plist-get package :local)))
 :render #'eglot-trx-docview-javascript--npm-render)

;;;; The `mdn' source

(defconst eglot-trx-docview-javascript--mdn-roots
  '((javascript . "Web/JavaScript/Reference/Global_Objects/")
    (dom . "Web/API/"))
  "The reference root of MDN for each kind of built-in.")

(defun eglot-trx-docview-javascript-mdn-url (builtin)
  "Return the URL of the MDN page of BUILTIN, a :js-builtin plist.
That is the page's index.json, its content as JSON."
  (format "https://developer.mozilla.org/%s/docs/%s%s/index.json"
          eglot-trx-docview-mdn-locale
          (alist-get (plist-get builtin :kind)
                     eglot-trx-docview-javascript--mdn-roots)
          (plist-get builtin :path)))

(defun eglot-trx-docview-javascript--mdn-search-url (builtin)
  "Return the URL of an MDN search for BUILTIN's name."
  (format "https://developer.mozilla.org/api/v1/search?q=%s&locale=%s&size=10"
          (url-hexify-string (plist-get builtin :name))
          (url-hexify-string eglot-trx-docview-mdn-locale)))

(defun eglot-trx-docview-javascript-mdn-search-hit (results builtin)
  "Return the URL of the page of BUILTIN among search RESULTS, or nil.
RESULTS is the parsed answer of MDN's search: the hit must be a page
named like BUILTIN's member, under the reference root of its kind."
  (let ((root (downcase (alist-get (plist-get builtin :kind)
                                   eglot-trx-docview-javascript--mdn-roots)))
        (name (downcase (plist-get builtin :name))))
    (cl-loop for doc across (plist-get results :documents)
             for url = (plist-get doc :mdn_url)
             for slug = (downcase (or (plist-get doc :slug) ""))
             when (and (stringp url)
                       (string-prefix-p root slug)
                       (string-suffix-p (concat "/" name) slug))
             return (concat "https://developer.mozilla.org" url "/index.json"))))

(defun eglot-trx-docview-javascript--mdn-page (status data done)
  "Call DONE with the MDN page in DATA, (URL . BODY), fetched with STATUS."
  (if (not (and (eq status 'ok) data))
      (funcall done status data)
    (condition-case err
        (funcall done 'ok (plist-get (eglot-trx-docview-javascript--json (cdr data))
                                     :doc))
      (error (funcall done 'error (error-message-string err))))))

(defun eglot-trx-docview-javascript--mdn-fetch (builtin done)
  "Fetch BUILTIN's MDN page, then call DONE.
If its URL is not a page, look for it with MDN's search."
  (let ((cancel nil) (alive t)
        (url (eglot-trx-docview-javascript-mdn-url builtin)))
    (setq cancel
          (eglot-trx-docview-fetch
           url
           (lambda (status body)
             (when alive
               (if (eq status 'ok)
                   (eglot-trx-docview-javascript--mdn-page
                    status (and body (cons url body)) done)
                 (setq cancel
                       (eglot-trx-docview-fetch
                        (eglot-trx-docview-javascript--mdn-search-url builtin)
                        (lambda (status body)
                          (when alive
                            (if-let* (((and (eq status 'ok) body))
                                      (hit (ignore-errors
                                             (eglot-trx-docview-javascript-mdn-search-hit
                                              (eglot-trx-docview-javascript--json body)
                                              builtin))))
                                (setq cancel
                                      (eglot-trx-docview-fetch
                                       hit
                                       (lambda (status body)
                                         (when alive
                                           (eglot-trx-docview-javascript--mdn-page
                                            status (and body (cons hit body))
                                            done)))))
                              ;; Not documented: nothing, rather than an error.
                              (funcall done 'ok nil)))))))))))
    (lambda ()
      (setq alive nil)
      (when cancel (funcall cancel)))))

(defun eglot-trx-docview-javascript--mdn-request (subject done)
  "Fetch the MDN page of SUBJECT's built-in, then call DONE.
Its payload is the page's plist, with the DOM to show as :dom."
  (if-let* ((builtin (plist-get subject :js-builtin)))
      (let ((inner nil)
            (shown eglot-trx-docview-current-key))
        (let ((outer (eglot-trx-docview-javascript--later
                      (lambda ()
                        (if (eglot-trx-docview-javascript--devdocs-covers-p
                             (plist-get builtin :qualified))
                            (funcall done 'ok nil)
                          (setq inner
                                (eglot-trx-docview-then
                                 (lambda (fetched)
                                   (eglot-trx-docview-javascript--mdn-fetch
                                    builtin fetched))
                                 (lambda (status doc)
                                   (if (or (not (and (eq status 'ok) doc))
                                           (and shown
                                                (equal shown (plist-get
                                                              doc :mdn_url))))
                                       (progn (funcall done status doc) nil)
                                     (eglot-trx-docview-javascript--mdn-parse
                                      doc done))))))))))
          (lambda ()
            (funcall outer)
            (when inner (funcall inner)))))
    (funcall done 'ok nil)
    nil))

(defconst eglot-trx-docview-javascript--mdn-skipped '("try_it")
  "Sections of MDN pages left out.")

(defconst eglot-trx-docview-javascript--mdn-last
  '("specifications" "browser_compatibility" "see_also")
  "Sections of MDN pages from which on nothing is shown.")

(defun eglot-trx-docview-javascript-mdn-html (doc)
  "Return the HTML to show for the MDN page DOC, a string.
That is its sections up to the examples (included if
`eglot-trx-docview-mdn-examples'), the specifications or the browser
compatibility tables."
  (let ((last (if eglot-trx-docview-mdn-examples
                  eglot-trx-docview-javascript--mdn-last
                (cons "examples" eglot-trx-docview-javascript--mdn-last))))
    (cl-loop for section across (plist-get doc :body)
             for value = (plist-get section :value)
             for id = (plist-get value :id)
             until (member id last)
             when (and (equal (plist-get section :type) "prose")
                       (not (member id eglot-trx-docview-javascript--mdn-skipped)))
             concat (concat
                     (when-let* ((title (plist-get value :title)))
                       (format "<%s>%s</%s>"
                               (if (plist-get value :isH3) "h4" "h3")
                               title
                               (if (plist-get value :isH3) "h4" "h3")))
                     (plist-get value :content)
                     "\n"))))

(defun eglot-trx-docview-javascript--prune (dom classes)
  "Remove the elements of DOM with one of CLASSES, then prune it.
Return DOM."
  (dolist (node (dom-search
                 dom (lambda (n)
                       (when-let* ((class (dom-attr n 'class)))
                         (cl-intersection (split-string class) classes
                                          :test #'equal)))))
    (dom-remove-node dom node))
  (eglot-trx-docview-prune dom))

(defun eglot-trx-docview-javascript--mdn-page-url (doc)
  "Return the URL of the MDN page DOC."
  (concat "https://developer.mozilla.org" (plist-get doc :mdn_url)))

(defun eglot-trx-docview-javascript--mdn-parse (doc done)
  "Parse the HTML of the MDN page DOC, then call DONE with DOC and its :dom.
The value is as for `eglot-trx-docview-parse-html'."
  (eglot-trx-docview-parse-html
   (eglot-trx-docview-javascript-mdn-html doc)
   (eglot-trx-docview-javascript--mdn-page-url doc)
   (lambda (dom)
     (append (list :dom (eglot-trx-docview-javascript--prune
                         dom '("example-header")))
             doc))
   done))

(defun eglot-trx-docview-javascript--mdn-render (doc)
  "Render the MDN page DOC, parsed."
  (let ((url (eglot-trx-docview-javascript--mdn-page-url doc)))
    (concat
     (propertize (or (plist-get doc :title) "") 'face 'eglot-trx-docview-title)
     "  " (eglot-trx-docview-javascript--link "MDN" url)
     "\n\n"
     (eglot-trx-docview-render-html (plist-get doc :dom) url))))

(eglot-trx-docview-define-source
 'mdn
 :title "MDN"
 :order 24
 :delay 0.3
 :request #'eglot-trx-docview-javascript--mdn-request
 :key (lambda (doc) (plist-get doc :mdn_url))
 :render #'eglot-trx-docview-javascript--mdn-render)

;;;; The `nodejs' source

(defconst eglot-trx-docview-javascript--node-pages
  '(("stream/web" . "webstreams") ("stream/consumers" . "webstreams")
    ("sys" . "util") ("sea" . "single-executable-applications"))
  "Node.js modules documented on a page not named after them.")

(defun eglot-trx-docview-javascript-node-page (module)
  "Return the name of the nodejs.org page documenting MODULE, such as \"fs\"."
  (or (cdr (assoc module eglot-trx-docview-javascript--node-pages))
      (car (split-string module "/"))))

(defun eglot-trx-docview-javascript-node-urls (module version)
  "Return the URLs of the JSON documentation of the Node.js MODULE.
That of Node.js VERSION (a major version, a string), if non-nil,
then that of the current release."
  (let ((page (eglot-trx-docview-javascript-node-page module)))
    (append (and version
                 (list (format "https://nodejs.org/docs/latest-v%s.x/api/%s.json"
                               version page)))
            (list (format "https://nodejs.org/api/%s.json" page)))))

(defun eglot-trx-docview-javascript-node-anchor (text)
  "Return the anchor nodejs.org gives to the heading TEXT.
\"fs.readFileSync(path[, options])\" has \"fsreadfilesyncpath-options\"."
  (string-replace
   " " "-"
   (replace-regexp-in-string "[^a-z0-9 _-]" ""
                             (downcase (string-replace "`" "" text)))))

(defconst eglot-trx-docview-javascript--node-keys
  '(:modules :classes :methods :classMethods :properties :events :globals
             :vars :miscs :ctors)
  "Keys of nodejs.org's JSON documentation holding entries.")

(defun eglot-trx-docview-javascript--node-entries (node)
  "Return the documentation entries in NODE, depth first."
  (cl-loop for key in eglot-trx-docview-javascript--node-keys
           append (cl-loop for child across (or (plist-get node key) [])
                           append (cons child
                                        (eglot-trx-docview-javascript--node-entries
                                         child)))))

(defun eglot-trx-docview-javascript-node-entry (json module path)
  "Return the entry of nodejs.org's JSON documentation JSON for PATH.
PATH is the dotted name in the Node.js MODULE, such as \"readFileSync\"
in \"fs\", or nil for the module itself.  Entries are named in their
heading like \"fs.readFileSync(path[, options])\": one whose heading
names the expected object is preferred."
  (let ((entries (eglot-trx-docview-javascript--node-entries json)))
    (if (null path)
        (car entries)
      (let* ((parts (split-string path "\\."))
             (name (car (last parts)))
             (owner (if (cdr parts)
                        (string-join (butlast parts) ".")
                      (eglot-trx-docview-javascript-node-name module)))
             (candidates (cl-remove-if-not
                          (lambda (e) (equal (plist-get e :name) name))
                          entries)))
        (or (cl-find-if (lambda (e)
                          (string-prefix-p
                           (concat owner "." name)
                           (string-replace "`" "" (or (plist-get e :textRaw) ""))))
                        candidates)
            (car candidates))))))

(defvar eglot-trx-docview-javascript--node-json nil
  "The last parsed JSON documents: an alist (URL . JSON), newest first.
The documents are large, so parsing one is worth remembering.")

(defun eglot-trx-docview-javascript--node-parse (url body)
  "Return the JSON BODY of URL, parsed, from a short memory."
  (or (cdr (assoc url eglot-trx-docview-javascript--node-json))
      (let ((json (eglot-trx-docview-javascript--json body)))
        (push (cons url json) eglot-trx-docview-javascript--node-json)
        (when (> (length eglot-trx-docview-javascript--node-json) 4)
          (setq eglot-trx-docview-javascript--node-json
                (seq-take eglot-trx-docview-javascript--node-json 4)))
        json)))

(defun eglot-trx-docview-javascript--nodejs-key (payload)
  "Return the key of the nodejs.org PAYLOAD: which entry it shows."
  (list (plist-get payload :url)
        (plist-get (plist-get payload :entry) :textRaw)))

(defun eglot-trx-docview-javascript--nodejs-page (url body module path shown done)
  "Call DONE with the payload for PATH in MODULE, from the JSON BODY of URL.
The entry's HTML is not parsed if SHOWN is its key.  Return a function
that cancels that, or nil."
  (condition-case err
      (let* ((entry (eglot-trx-docview-javascript-node-entry
                     (eglot-trx-docview-javascript--node-parse url body)
                     module path))
             (payload (and entry
                           (list :entry entry
                                 :url (string-remove-suffix ".json" url)))))
        (if (or (null payload)
                (equal shown (eglot-trx-docview-javascript--nodejs-key payload)))
            (progn (funcall done 'ok payload) nil)
          (eglot-trx-docview-parse-html
           (eglot-trx-docview-javascript-node-html entry) nil
           (lambda (dom)
             (append payload (list :dom (eglot-trx-docview-prune dom))))
           done)))
    (error (funcall done 'error (error-message-string err)) nil)))

(defun eglot-trx-docview-javascript--nodejs-request (subject done)
  "Fetch the nodejs.org documentation of SUBJECT's Node.js API, then call DONE."
  (if-let* ((module (plist-get subject :node-module)))
      (let* ((path (plist-get subject :node-path))
             (name (concat (eglot-trx-docview-javascript-node-name module)
                           (and path (concat "." path))))
             (shown eglot-trx-docview-current-key)
             (inner nil)
             (outer
              (eglot-trx-docview-javascript--later
               (lambda ()
                 (if (eglot-trx-docview-javascript--devdocs-covers-p name)
                     (funcall done 'ok nil)
                   (setq inner
                         (eglot-trx-docview-then
                          (lambda (fetched)
                            (eglot-trx-docview-javascript--fetch-first
                             (eglot-trx-docview-javascript-node-urls
                              module (plist-get subject :node-version))
                             fetched))
                          (lambda (status data)
                            (if (not (and (eq status 'ok) data))
                                (progn (funcall done status data) nil)
                              (eglot-trx-docview-javascript--nodejs-page
                               (car data) (cdr data) module path shown
                               done))))))))))
        (lambda ()
          (funcall outer)
          (when inner (funcall inner))))
    (funcall done 'ok nil)
    nil))

(defun eglot-trx-docview-javascript--node-markup (text)
  "Return the nodejs.org parameter TEXT, in markdown, as HTML."
  (let ((html (xml-escape-string text)))
    ;; Reference links, whose targets are elsewhere: "[text][]".
    (setq html (replace-regexp-in-string "\\[\\([^]]+\\)\\]\\[[^]]*\\]" "\\1" html))
    (setq html (replace-regexp-in-string "`\\([^`]+\\)`" "<code>\\1</code>" html))
    (setq html (replace-regexp-in-string "\\*\\*\\([^*]+\\)\\*\\*"
                                         "<strong>\\1</strong>" html))
    (replace-regexp-in-string "{\\([^}]+\\)}" "<code>&lt;\\1&gt;</code>" html)))

(defun eglot-trx-docview-javascript--node-params (params)
  "Return the HTML list of the nodejs.org signature PARAMS, or nil."
  (when (and params (> (length params) 0))
    (concat "<ul>"
            (cl-loop for param across params
                     concat (concat "<li>"
                                    (eglot-trx-docview-javascript--node-markup
                                     (or (plist-get param :textRaw) ""))
                                    (eglot-trx-docview-javascript--node-params
                                     (plist-get param :options))
                                    "</li>"))
            "</ul>")))

(defun eglot-trx-docview-javascript-node-html (entry)
  "Return the HTML to show for the nodejs.org documentation ENTRY."
  (concat
   (when-let* ((stability (plist-get entry :stabilityText)))
     (format "<p><em>Stability: %s - %s</em></p>"
             (or (plist-get entry :stability) "")
             (xml-escape-string stability)))
   ;; Overloads share the description: one signature is enough.
   (when-let* ((signature (seq-first (plist-get entry :signatures))))
     (eglot-trx-docview-javascript--node-params
      (vconcat (plist-get signature :params)
               (when-let* ((return (plist-get signature :return)))
                 (vector return)))))
   (or (plist-get entry :desc) "")))

(defun eglot-trx-docview-javascript--nodejs-render (payload)
  "Render the nodejs.org PAYLOAD of `eglot-trx-docview-javascript--nodejs-request'."
  (let* ((entry (plist-get payload :entry))
         (heading (string-replace "`" "" (or (plist-get entry :textRaw)
                                             (plist-get entry :name) "")))
         (page (concat (plist-get payload :url) ".html"))
         (url (concat page "#" (eglot-trx-docview-javascript-node-anchor heading))))
    (concat
     (propertize heading 'face 'eglot-trx-docview-title)
     "  " (eglot-trx-docview-javascript--link "nodejs.org" url)
     "\n\n"
     (eglot-trx-docview-render-html (plist-get payload :dom) page))))

(eglot-trx-docview-define-source
 'nodejs
 :title "Node.js"
 :order 26
 :delay 0.3
 :request #'eglot-trx-docview-javascript--nodejs-request
 :key #'eglot-trx-docview-javascript--nodejs-key
 :render #'eglot-trx-docview-javascript--nodejs-render)

(provide 'eglot-trx-docview-javascript)
;;; eglot-trx-docview-javascript.el ends here
