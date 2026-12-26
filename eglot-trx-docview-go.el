;;; eglot-trx-docview-go.el --- Go documentation for the documentation view  -*- lexical-binding: t; -*-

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

;; Go support for the documentation view.
;;
;; The subject of the documentation view gets, in Go buffers:
;;   :go-package  the import path of the symbol's package
;;   :go-version  the version of its module: from the module cache
;;                (v1.2.3), of the Go distribution for the standard
;;                library (go1.25.1), or nil for the main module
;;   :go-pkgsite  the path of the package's page on pkg.go.dev, such
;;                as \"golang.org/x/text@v0.31.0/language\" or
;;                \"strings@go1.25.1\"
;;   :go-symbol   the symbol, qualified by its type for methods
;;                (\"Builder.WriteString\"), or nil for a package
;;   :go-dir      the directory of the definition, if any
;; and the names \"strings.Builder.WriteString\" and
;; \"Builder.WriteString\", for DevDocs.
;;
;; The package is found from the definition's directory: the module
;; path in its go.mod, the module cache's @VERSION directories, the
;; Go distribution's VERSION file.  When gopls links the symbol in its
;; hover (with markdown hovers, unless its `linksInHover' setting is
;; false), the link is used instead.  The symbol comes from the
;; hover's declaration.
;;
;; The `go-doc' source shows what \"go doc\" says, offline: for a type,
;; its declaration, documentation, constructors and methods; for a
;; package, its documentation and index.
;;
;; The `pkg-go-dev' source shows the symbol's part of its pkg.go.dev
;; page, with examples.  Only for public modules and the standard
;; library.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'dom)
(require 'url-util)
(require 'eglot)
(require 'eglot-trx)
(require 'eglot-trx-docview)

(defcustom eglot-trx-docview-go-program "go"
  "The go command, used by the `go-doc' source."
  :type 'string
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-go-pkgsite-url "https://pkg.go.dev"
  "Base URL of the pkgsite the `pkg-go-dev' source reads.
Another instance of pkgsite, such as a company's own, works too.  If it
is on this machine or a private network, uses HTTP, or a port other than
443, its host must be in `eglot-trx-download-local-hosts'."
  :type 'string
  :group 'eglot-trx-docview)

;;;; The subject

(defun eglot-trx-docview-go-parse-link (url)
  "Return what the documentation link URL designates, as a plist, or nil.
URL is like https://pkg.go.dev/PATH[@VERSION][/SUBDIR][#SYMBOL], as
gopls makes them.  The plist has :package (the import path), :version
\(or nil), :pkgsite (the page's path) and :symbol (or nil)."
  (when (and (stringp url)
             (string-match "\\`https?://[^/]+/\\([^#?]+\\)\\(?:#\\(.+\\)\\)?\\'"
                           url))
    (let* ((path (match-string 1 url))
           (symbol (match-string 2 url))
           (version (and (string-match "@\\([^/]+\\)" path)
                         (match-string 1 path))))
      (list :package (replace-regexp-in-string "@[^/]+" "" path)
            :version version
            :pkgsite path
            :symbol (and symbol (not (string-prefix-p "pkg-" symbol))
                         (url-unhex-string symbol))))))

(defun eglot-trx-docview-go--module-path (go-mod)
  "Return the module path declared in the file GO-MOD, or nil."
  (with-temp-buffer
    (ignore-errors (insert-file-contents go-mod nil 0 4096))
    (goto-char (point-min))
    (and (re-search-forward
          "^module[ \t]+\"?\\([^\" \t\n/]+\\(?:/[^\" \t\n]*\\)?\\)" nil t)
         (match-string 1))))

(defun eglot-trx-docview-go--distribution-version (dir)
  "Return the version of the Go distribution containing DIR, or nil.
It is in the file VERSION at the top of the distribution."
  (when-let* ((root (locate-dominating-file dir "VERSION"))
              ((file-directory-p (expand-file-name "src" root))))
    (with-temp-buffer
      (ignore-errors (insert-file-contents (expand-file-name "VERSION" root)
                                           nil 0 256))
      (goto-char (point-min))
      (and (looking-at "\\(go[0-9][0-9a-z.]*\\)$")
           (match-string 1)))))

(defun eglot-trx-docview-go-package-of-dir (dir)
  "Return the package in directory DIR, as a plist, or nil.
The plist has :package (the import path), :version (or nil) and
:pkgsite (the path of its pkg.go.dev page).  They come from the
go.mod of the module containing DIR: its module path, the version in
the name of module cache directories (MODULE@VERSION), and, for the
standard library (module \"std\" or \"cmd\"), the version of the Go
distribution."
  (when-let* ((root (locate-dominating-file dir "go.mod"))
              (module (eglot-trx-docview-go--module-path
                       (expand-file-name "go.mod" root))))
    (let* ((rel (file-relative-name (directory-file-name
                                     (expand-file-name dir))
                                    (expand-file-name root)))
           (rel (unless (equal rel ".") rel))
           (base (file-name-nondirectory (directory-file-name root)))
           (version (and (string-match "@\\([^/]+\\)\\'" base)
                         (match-string 1 base))))
      (cond
       ((and rel (string-match "\\(?:\\`\\|/\\)vendor/\\(.+\\)\\'" rel))
        (let ((package (match-string 1 rel)))
          (list :package package :pkgsite package)))
       ((member module '("std" "cmd"))
        (let* ((package (if (equal module "cmd")
                            (if rel (concat "cmd/" rel) "cmd")
                          rel))
               (version (eglot-trx-docview-go--distribution-version root)))
          (when package
            (list :package package :version version
                  :pkgsite (if version (concat package "@" version)
                             package)))))
       (t
        (list :package (if rel (concat module "/" rel) module)
              :version version
              :pkgsite (concat module (and version (concat "@" version))
                               (and rel (concat "/" rel)))))))))

(defun eglot-trx-docview-go--hover-text (hover)
  "Return the text of the Hover HOVER, a string, or nil."
  (let ((contents (plist-get hover :contents)))
    (cond ((stringp contents) contents)
          ((plist-get contents :value))
          ((vectorp contents)
           (mapconcat (lambda (c) (if (stringp c) c (plist-get c :value)))
                      contents "\n")))))

(defun eglot-trx-docview-go-hover-link (hover)
  "Return the documentation link of gopls's HOVER, or nil.
gopls ends markdown hovers with a link like
\[`fmt.Println` on pkg.go.dev](https://pkg.go.dev/fmt#Println)."
  (when-let* ((text (eglot-trx-docview-go--hover-text hover)))
    (let ((start 0) found)
      (while (string-match "\\[`[^`]+` on [^]]+\\](\\([^)\s]+\\))" text start)
        (setq found (match-string 1 text)
              start (match-end 0)))
      found)))

(defun eglot-trx-docview-go-hover-symbol (hover symbol)
  "Return the name to document SYMBOL by, from gopls's HOVER of it.
The hover starts with the declaration: a method's gives its type, as
in \"Builder.WriteString\"; a package's, nil.  Otherwise SYMBOL."
  (let ((text (eglot-trx-docview-go--hover-text hover))
        (case-fold-search nil))
    (cond
     ((null text) symbol)
     ((string-match "\\`\\(?:```go\n\\)?package " text) nil)
     ((string-match
       (concat "^func (\\(?:[[:alnum:]_]+ \\)?\\*?\\(?:[[:alnum:]_]+\\.\\)?"
               "\\([[:alnum:]_]+\\)[^)]*) \\([[:alnum:]_]+\\)")
       text)
      (concat (match-string 1 text) "." (match-string 2 text)))
     (t symbol))))

(defun eglot-trx-docview-go--definition (subject)
  "Return (FILE . RANGE) of the first Go definition of SUBJECT, or nil."
  (cl-loop for loc in (plist-get subject :definitions)
           for uri = (plist-get loc :uri)
           for file = (and (stringp uri) (string-prefix-p "file:" uri)
                           (eglot-uri-to-path uri))
           when (and file (string-suffix-p ".go" file))
           return (cons file (plist-get loc :range))))

(defun eglot-trx-docview-go--import-at (file range)
  "Return the import path of the import spec at RANGE of FILE, or nil.
gopls defines the name of an imported package, in a selector such as
fmt.Println, by its import spec."
  (when-let* ((line (plist-get (plist-get range :start) :line)))
    (with-temp-buffer
      (if-let* ((buffer (find-buffer-visiting file)))
          (insert-buffer-substring buffer)
        (ignore-errors (insert-file-contents file)))
      (goto-char (point-min))
      (forward-line line)
      (and (looking-at "[ \t]*\\(?:import[ \t]+\\)?\\(?:[[:alnum:]_.]+[ \t]+\\)?\
\"\\([^\"]+\\)\"")
           (match-string-no-properties 1)))))

(defun eglot-trx-docview-go--std-p (path)
  "Non-nil if import PATH is of the standard library.
Its first element has no dot, unlike those of modules."
  (not (string-search "." (car (split-string path "/")))))

(defun eglot-trx-docview-go--add (subject)
  "Return SUBJECT with the Go package and symbol it is about."
  (let* ((hover (plist-get subject :hover))
         (definition (eglot-trx-docview-go--definition subject))
         (dir (and definition (file-name-directory (car definition))))
         (linked (eglot-trx-docview-go-parse-link
                  (eglot-trx-docview-go-hover-link hover)))
         (symbol (if linked
                     (plist-get linked :symbol)
                   (eglot-trx-docview-go-hover-symbol
                    hover (plist-get subject :symbol))))
         (import (and (not linked) (null symbol) definition
                      (eglot-trx-docview-go--import-at (car definition)
                                                       (cdr definition))))
         (package (cond (linked)
                        (import
                         ;; The package of an import spec: its directory
                         ;; is unknown, so go doc uses the import path.
                         (setq dir nil)
                         (list :package import :pkgsite import))
                        (dir (eglot-trx-docview-go-package-of-dir dir)))))
    (when dir
      (setq subject (plist-put subject :go-dir dir)))
    (if (not (or package dir))
        subject
      (let ((path (plist-get package :package)))
        (setq subject (plist-put subject :go-package path))
        (setq subject (plist-put subject :go-version
                                 (plist-get package :version)))
        (setq subject (plist-put subject :go-pkgsite
                                 (plist-get package :pkgsite)))
        (setq subject (plist-put subject :go-symbol symbol))
        (if (and symbol path)
            (eglot-trx-docview-add-names
             subject (concat (car (last (split-string path "/"))) "." symbol)
             symbol)
          subject)))))

(defun eglot-trx-docview-go--subject (subject done)
  "Add the Go package and symbol to SUBJECT, then call DONE."
  (funcall done (if (derived-mode-p '(go-mode go-ts-mode))
                    (eglot-trx-docview-go--add subject)
                  subject))
  nil)

(add-hook 'eglot-trx-docview-subject-functions #'eglot-trx-docview-go--subject)

;;;; The `go-doc' source

(defun eglot-trx-docview-go-doc-args (subject)
  "Return the arguments of \"go doc\" documenting SUBJECT, or nil.
The package is given by its directory, except in the module cache,
whose directories \"go doc\" refuses: there by its import path, which
works in modules that require it."
  (let* ((dir (plist-get subject :go-dir))
         (package (if (and dir (not (string-search "@" dir)))
                      (directory-file-name dir)
                    (plist-get subject :go-package)))
         (symbol (plist-get subject :go-symbol)))
    (when package
      (append
       ;; -u to document unexported symbols, but not for packages:
       ;; their index would list unexported names too.
       (and symbol
            (let ((case-fold-search nil))
              (string-match-p "\\(?:\\`\\|\\.\\)[[:lower:]_]" symbol))
            (list "-u"))
       (list "--" package)
       (and symbol (list symbol))))))

(declare-function eglot-trx-sandbox-tool-command "eglot-trx-sandbox-eglot")

(defun eglot-trx-docview-go--doc-failure (errors)
  "Return a message if ERRORS says that \"go doc\" could not do its work.
ERRORS is its error output.  Return nil if it just found nothing."
  (cond
   ((string-match "^\\(?:bwrap\\|sandbox-exec\\|prlimit\\|env\\|sh\\): .*" errors)
    (format "The sandbox of go doc failed: %s" (match-string 0 errors)))
   ;; Set in the sandbox, which has no network.
   ((string-search "GOPROXY=off" errors)
    "A module is not downloaded: run \"go mod download\"")))

(defun eglot-trx-docview-go--doc-request (subject done)
  "Run \"go doc\" for SUBJECT, then call DONE with its output.
With `eglot-trx-sandbox-mode', it runs in a sandbox."
  (if-let* ((args (eglot-trx-docview-go-doc-args subject))
            (program (executable-find eglot-trx-docview-go-program)))
      (condition-case err
          (eglot-trx-docview-go--run-doc
           (let ((command (cons program (cons "doc" args))))
             (if (bound-and-true-p eglot-trx-sandbox-mode)
                 (eglot-trx-sandbox-tool-command 'eglot-trx-go-doc command)
               command))
           args done)
        (error (funcall done 'error (error-message-string err))
               nil))
    (funcall done 'ok nil)
    nil))

(defun eglot-trx-docview-go--run-doc (command args done)
  "Run COMMAND, \"go doc\" with ARGS, then call DONE with its output.
Return a function that cancels this."
  (let* ((mode major-mode)
         (buffer (generate-new-buffer " *eglot-trx go doc*" t))
         (errors (generate-new-buffer " *eglot-trx go doc errors*" t))
         (clean-up (lambda ()
                     (kill-buffer buffer)
                     (when-let* ((p (get-buffer-process errors)))
                       (delete-process p))
                     (kill-buffer errors)))
         (proc
          (condition-case err
              (make-process
               :name "eglot-trx-go-doc"
               :buffer buffer
               :command command
               :connection-type 'pipe
               :noquery t
               :stderr errors
               :sentinel
               (lambda (proc _event)
                 (unless (process-live-p proc)
                   (let* ((output (with-current-buffer buffer (buffer-string)))
                          (ok (eql 0 (process-exit-status proc)))
                          (failure
                           (and (not ok)
                                (not (process-get proc 'cancelled))
                                (progn
                                  ;; It may not all have been read.
                                  (when-let* ((p (get-buffer-process errors)))
                                    (while (accept-process-output p 0.1 nil t)))
                                  (eglot-trx-docview-go--doc-failure
                                   (with-current-buffer errors
                                     (buffer-string)))))))
                     (funcall clean-up)
                     (cond
                      ((process-get proc 'cancelled))
                      (failure (funcall done 'error failure))
                      ;; Otherwise, failing means "no such symbol" or a
                      ;; package outside the build: nothing to show.
                      (t (funcall done 'ok
                                  (and ok (not (string-blank-p output))
                                       (list :text output :mode mode
                                             :args args)))))))))
            (error (funcall clean-up)
                   (signal (car err) (cdr err))))))
    (lambda ()
      (process-put proc 'cancelled t)
      (when (process-live-p proc) (delete-process proc)))))

(defun eglot-trx-docview-go--code-mode (mode)
  "Return the major mode to fontify Go code with, MODE if it is one."
  (cond ((and mode (provided-mode-derived-p mode '(go-mode go-ts-mode))) mode)
        ((and (fboundp 'go-ts-mode) (fboundp 'treesit-ready-p)
              (treesit-ready-p 'go t))
         'go-ts-mode)
        ((fboundp 'go-mode) 'go-mode)))

(defun eglot-trx-docview-go-render-doc (text &optional mode)
  "Return the output TEXT of \"go doc\" for display.
Declarations are fontified in major MODE.  Documentation, indented by
four spaces in TEXT, is unindented.  The package line becomes a note."
  (let ((mode (eglot-trx-docview-go--code-mode mode))
        (lines (split-string (string-trim-right text) "\n"))
        (out nil) (code nil))
    (cl-flet ((flush ()
                (when code
                  (let ((block (string-join (nreverse code) "\n")))
                    (push (or (and mode (eglot-trx-docview--fontify block mode))
                              block)
                          out))
                  (setq code nil))))
      (when (and lines (string-prefix-p "package " (car lines)))
        (push (propertize (pop lines) 'face 'eglot-trx-docview-note) out)
        (when (and lines (string-empty-p (car lines)))
          (push (pop lines) out)))
      (dolist (line lines)
        (cond ((string-prefix-p "    " line)
               (flush)
               (push (substring line 4) out))
              ((string-empty-p line)
               (flush)
               (push line out))
              (t (push line code))))
      (flush))
    (string-join (nreverse out) "\n")))

(eglot-trx-docview-define-source
 'go-doc
 :title "go doc"
 :order 20
 :delay 0.2
 :request #'eglot-trx-docview-go--doc-request
 :key (lambda (payload) (plist-get payload :text))
 :render (lambda (payload)
           (eglot-trx-docview-go-render-doc (plist-get payload :text)
                                            (plist-get payload :mode))))

;;;; The `pkg-go-dev' source

(defcustom eglot-trx-docview-go-pkgsite-unversioned nil
  "Whether the `pkg-go-dev' source reads the pages of unversioned modules.
Those are the modules being worked on (the main module, those of a
go.work or replaced by directories), whose pages, if they are
published at all, are of their latest release.  The source never
reads the pages of modules matching GOPRIVATE."
  :type 'boolean
  :group 'eglot-trx-docview)

(defvar eglot-trx-docview-go--goprivate 'unknown
  "The value of GOPRIVATE, from \"go env\", or `unknown' until asked.")

(defun eglot-trx-docview-go--goprivate ()
  "Return the patterns of GOPRIVATE, a list of strings.
It is read from \"go env\" once, so the go env file counts too."
  (when (eq eglot-trx-docview-go--goprivate 'unknown)
    (setq eglot-trx-docview-go--goprivate
          (or (ignore-errors
                (with-temp-buffer
                  (and (eql 0 (call-process eglot-trx-docview-go-program
                                            nil '(t nil) nil
                                            "env" "GOPRIVATE"))
                       (string-trim (buffer-string)))))
              (getenv "GOPRIVATE")
              "")))
  (split-string eglot-trx-docview-go--goprivate "," t "[ \t]+"))

(defun eglot-trx-docview-go-private-p (path &optional patterns)
  "Non-nil if import PATH matches one of PATTERNS, by default GOPRIVATE.
As the go command does, a pattern matches PATH if it matches a prefix
of its elements, each a glob as in `wildcard-to-regexp'."
  (let ((elements (split-string path "/")))
    (cl-some
     (lambda (pattern)
       (let ((globs (split-string (string-trim pattern "/+" "/+") "/")))
         (and (<= (length globs) (length elements))
              (cl-every (lambda (glob element)
                          (string-match-p (wildcard-to-regexp glob) element))
                        globs elements))))
     (or patterns (eglot-trx-docview-go--goprivate)))))

(defun eglot-trx-docview-go-pkgsite-page (subject)
  "Return the URL of the pkgsite page documenting SUBJECT, or nil.
The page is that of the version of the module in use.  There is none
for private modules, nor, unless `eglot-trx-docview-go-pkgsite-unversioned',
for unversioned modules."
  (when-let* ((path (plist-get subject :go-pkgsite))
              (package (plist-get subject :go-package))
              ((or (eglot-trx-docview-go--std-p package)
                   (plist-get subject :go-version)
                   eglot-trx-docview-go-pkgsite-unversioned))
              ((not (eglot-trx-docview-go-private-p package))))
    (concat (string-remove-suffix "/" eglot-trx-docview-go-pkgsite-url)
            "/" path)))

(defun eglot-trx-docview-go--has-class (node class)
  "Non-nil if DOM NODE has CLASS among its classes."
  (when-let* ((classes (and (consp node) (dom-attr node 'class))))
    (member class (split-string classes))))

(defun eglot-trx-docview-go--ancestor (dom node pred)
  "Return the nearest ancestor of NODE in DOM satisfying PRED, or nil."
  (cl-loop for parent = (dom-parent dom node) then (dom-parent dom parent)
           while parent
           when (funcall pred parent) return parent))

(defconst eglot-trx-docview-go--noise-classes
  '("Documentation-idLink" "Documentation-declarationLink"
    "Documentation-exampleButtonsContainer" "Documentation-sinceVersion"
    "Documentation-exampleError")
  "Classes of pkgsite elements that are noise in the documentation view.")

(defun eglot-trx-docview-go--clean (dom)
  "Remove pkgsite's widgets from DOM and mark its code as Go, in place.
Return DOM."
  (eglot-trx-docview-remove-nodes
   dom
   (lambda (n)
     (or (cl-some (lambda (c) (eglot-trx-docview-go--has-class n c))
                  eglot-trx-docview-go--noise-classes)
         ;; Anchors such as that of "Example ¶".
         (and (eq (dom-tag n) 'a)
              (equal (string-trim (dom-inner-text n)) "¶")))))
  (dolist (pre (dom-by-tag dom 'pre))
    (unless (eglot-trx-docview-go--has-class
             pre "Documentation-exampleOutputContainer")
      (dom-set-attribute pre 'data-language "go")))
  (eglot-trx-docview-prune dom))

(defun eglot-trx-docview-go-pkgsite-extract (dom symbol)
  "Return the part of the pkgsite page DOM documenting SYMBOL, or nil.
SYMBOL nil means the package: its overview.  A type's part stops
before its constructors and methods, which have their own."
  (if (null symbol)
      (when-let* ((overview (car (dom-by-class dom "\\`Documentation-overview\\'"))))
        (dolist (h (dom-by-tag overview 'h3)) (dom-remove-node overview h))
        (eglot-trx-docview-go--clean overview))
    (when-let* ((node (car (dom-search dom (lambda (n)
                                             (equal (dom-attr n 'id) symbol))))))
      (if (eq (dom-tag node) 'h4)
          ;; Functions, types and methods: a div with their heading,
          ;; declaration, documentation and examples; the heading is
          ;; left out.
          (let ((part (dom-parent dom node)))
            ;; The heading says what the declaration below it does.
            (dom-remove-node part node)
            (dolist (child (dom-children part))
              (when (or (eglot-trx-docview-go--has-class
                         child "Documentation-typeFunc")
                        (eglot-trx-docview-go--has-class
                         child "Documentation-typeMethod"))
                (dom-remove-node part child)))
            (eglot-trx-docview-go--clean part))
        ;; Variables and constants: a span in a declaration, documented
        ;; by the elements following the declaration.
        (when-let* ((decl (eglot-trx-docview-go--ancestor
                           dom node
                           (lambda (n) (eglot-trx-docview-go--has-class
                                        n "Documentation-declaration"))))
                    (parent (dom-parent dom decl)))
          (eglot-trx-docview-go--clean
           (apply #'dom-node 'div nil
                  (cons decl
                        (cl-loop for sib in (cdr (memq decl (dom-children parent)))
                                 until (and (consp sib)
                                            (or (memq (dom-tag sib) '(div h3 h4))
                                                (eglot-trx-docview-go--has-class
                                                 sib "Documentation-declaration")))
                                 collect sib)))))))))

(defun eglot-trx-docview-go--pkgsite-request (subject done)
  "Fetch the pkgsite page of SUBJECT, then call DONE with its part."
  (if-let* ((url (eglot-trx-docview-go-pkgsite-page subject)))
      (let ((symbol (plist-get subject :go-symbol))
            (version (plist-get subject :go-version))
            (package (plist-get subject :go-package)))
        (eglot-trx-docview-then
         (lambda (fetched) (eglot-trx-docview-fetch url fetched))
         (lambda (status body)
           (cond
            ;; Modules that are not public: nothing to show.
            ((and (eq status 'error) (equal body "HTTP 404"))
             (funcall done 'ok nil)
             nil)
            ((not (and (eq status 'ok) body))
             (funcall done status body)
             nil)
            (t
             (eglot-trx-docview-parse-html
              body url
              (lambda (dom)
                (when-let* ((part (eglot-trx-docview-go-pkgsite-extract
                                   dom symbol)))
                  (list :url url :package package :version version
                        :symbol symbol :dom part)))
              done))))))
    (funcall done 'ok nil)
    nil))

(defun eglot-trx-docview-go--pkgsite-render (payload)
  "Render the pkgsite PAYLOAD of `eglot-trx-docview-go--pkgsite-request'."
  (let ((url (plist-get payload :url)))
    (concat (propertize
             (concat (if (string-match "\\`https?://\\([^/]+\\)" url)
                         (match-string 1 url)
                       url)
                     " · " (plist-get payload :package)
                     (if-let* ((v (plist-get payload :version)))
                         (concat " " v) ""))
             'face 'eglot-trx-docview-note)
            "\n\n"
            (eglot-trx-docview-render-html (plist-get payload :dom) url))))

(eglot-trx-docview-define-source
 'pkg-go-dev
 :title "pkg.go.dev"
 :order 25
 :delay 0.3
 :request #'eglot-trx-docview-go--pkgsite-request
 :key (lambda (payload) (list (plist-get payload :url)
                              (plist-get payload :symbol)))
 :render #'eglot-trx-docview-go--pkgsite-render)

(provide 'eglot-trx-docview-go)
;;; eglot-trx-docview-go.el ends here
