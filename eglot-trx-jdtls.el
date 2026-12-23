;;; eglot-trx-jdtls.el --- eglot-trx extensions for the Eclipse JDT language server  -*- lexical-binding: t; -*-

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

;; Extensions specific to jdtls, the Eclipse JDT language server for
;; Java (https://github.com/eclipse-jdtls/eclipse.jdt.ls), using its
;; LSP extensions.  This file is loaded automatically when a
;; `jdtls/...' extension is enabled.
;;
;; `jdtls/semantic-tokens' teaches Eglot jdtls's non-standard semantic
;; token types (records, annotation members) and modifiers (access
;; modifiers, constructors, generics...), with faces you can
;; customize.
;;
;; `jdtls/class-files' lets you visit classes that only exist as
;; bytecode (the JDK, libraries): jdtls refers to them with jdt://
;; URIs, whose source (attached, or decompiled) is shown in a
;; read-only buffer that jdtls manages, so navigation keeps working
;; from there.  The server must be restarted for this to take effect.
;;
;; `jdtls/code-lens' turns on jdtls's references and implementations
;; code lenses and runs their commands, which jdtls leaves to the
;; client.  The generic `code-lens' extension displays them.  The
;; server must be restarted for this to take effect.
;;
;; `jdtls/prompts' adds the code actions that jdtls only offers to
;; clients that can ask the user for details: generate constructors,
;; hashCode()/equals(), toString(), delegate methods, override or
;; implement methods, choose the getters and setters to generate,
;; choose among ambiguous imports, extract an interface, and move
;; classes, types and members.  The server must be restarted for this
;; to take effect.
;;
;; `jdtls/status' shows in the mode line when jdtls is starting or has
;; a problem.
;;
;; `jdtls/commands' provides project commands: build the workspace,
;; reload the build configuration (pom.xml, build.gradle...), copy the
;; classpath, go to the super implementation of a method, and show
;; jdtls's view of the projects.
;;
;; `jdtls/format-settings' answers jdtls's questions about the
;; indentation of a file (java.format.tabSize, insertSpaces) from the
;; buffer's settings, so code that jdtls generates is indented like
;; the rest of the file.
;;
;; `jdtls/ignores' adds the directories eglot-trx-ignores ignores (see
;; docs/IgnoreFiles.org) to java.import.exclusions.
;;
;; `eglot-trx-jdtls-contact' builds the command starting jdtls, for
;; `eglot-server-programs': it finds a Lombok jar, adds JVM arguments
;; and passes the bundles (e.g. java-debug) that exist.
;;
;; The commands are in `eglot-trx-jdtls-command-map'.

;;; Code:

(require 'cl-lib)
(require 'crm)
(require 'eglot)
(require 'jsonrpc)
(require 'url-util)
(require 'xref)
(require 'eglot-trx)
(require 'eglot-trx-ignores-eglot)

(defgroup eglot-trx-jdtls nil
  "Extensions of eglot-trx for the Eclipse JDT language server."
  :group 'eglot-trx
  :prefix "eglot-trx-jdtls-")

(defconst eglot-trx-jdtls--server-names '("JDT Language Server (Standard)")
  "The names jdtls reports in its serverInfo.
Its \"Syntax\" server, which only parses files, is not included.")

(defun eglot-trx-jdtls--server-p (server)
  "Non-nil if SERVER is jdtls.
Before initialization, judge by its command line: the jdtls launcher
script, or Java running the Equinox launcher jar."
  (or (member (eglot-trx-server-name server) eglot-trx-jdtls--server-names)
      (eglot-trx-server-command-p server "jdtls")
      (when-let* ((proc (ignore-errors (jsonrpc--process server))))
        (cl-some (lambda (arg)
                   (and (stringp arg)
                        (string-match-p "org\\.eclipse\\.equinox\\.launcher"
                                        arg)))
                 (process-command proc)))))

(defun eglot-trx-jdtls--live-servers ()
  "Return the running jdtls servers."
  (cl-loop for servers being the hash-values of eglot--servers-by-project
           append (cl-remove-if-not
                   (lambda (s) (and (jsonrpc-running-p s)
                                    (eglot-trx-jdtls--server-p s)))
                   servers)))

(defun eglot-trx-jdtls--server (&optional extension)
  "Return the jdtls server for the current buffer, or signal an error.
Outside managed buffers (e.g. in pom.xml), use the jdtls server of the
buffer's project.  If EXTENSION, it must be enabled for that server."
  (let ((server (or (when-let* ((s (eglot-current-server)))
                      (and (eglot-trx-jdtls--server-p s) s))
                    (cl-find-if #'eglot-trx-jdtls--server-p
                                (gethash (eglot--current-project)
                                         eglot--servers-by-project))
                    (user-error "No jdtls server for this buffer"))))
    (when (and extension
               (not (eglot-trx-enabled-for-server-p extension server)))
      (user-error "Extension `%s' is not enabled for this server \
(see `eglot-trx-status')" extension))
    server))

(defun eglot-trx-jdtls--request (server method params &rest args)
  "Send request METHOD with PARAMS to SERVER; return the result.
ARGS are keyword arguments of `eglot--request', such as :timeout."
  (apply #'eglot--request server method params args))

(defun eglot-trx-jdtls--execute-command (server command &rest arguments)
  "Ask SERVER to execute its COMMAND with ARGUMENTS; return the result."
  (eglot-trx-jdtls--request server :workspace/executeCommand
                            `(:command ,command :arguments ,(vconcat arguments))))

(defun eglot-trx-jdtls--buffer-uri ()
  "Return the LSP URI of the current buffer's file."
  (or (and (eglot-managed-p) (plist-get (eglot--TextDocumentIdentifier) :uri))
      (and buffer-file-name (eglot-path-to-uri buffer-file-name))
      (user-error "Buffer is not visiting a file")))

(defun eglot-trx-jdtls--apply-edit (server edit)
  "Apply the WorkspaceEdit EDIT from SERVER, if any."
  (when edit
    (eglot--apply-workspace-edit server edit this-command)))

;;;; Choosing

(defun eglot-trx-jdtls--labelled (items label)
  "Return an alist (LABEL . ITEM) for ITEMS, with unique labels.
LABEL is a function returning an item's label."
  (let ((seen (make-hash-table :test #'equal)))
    (mapcar (lambda (item)
              (let* ((l (funcall label item))
                     (n (cl-incf (gethash l seen 0))))
                (cons (if (> n 1) (format "%s <%d>" l n) l) item)))
            items)))

(defun eglot-trx-jdtls--choose-many (prompt items label &optional picked)
  "Let the user choose some of ITEMS; return them, in order.
PROMPT is the prompt, without the colon.  LABEL is a function returning
an item's label.  Items for which PICKED returns non-nil are chosen by
default.  Choices are separated by semicolons; \"*\" chooses all."
  (let* ((alist (eglot-trx-jdtls--labelled items label))
         (defaults (and picked
                        (cl-loop for (l . item) in alist
                                 when (funcall picked item) collect l)))
         (crm-separator (propertize "[ \t]*;[ \t]*"
                                    'separator ";"
                                    'description "semicolon-separated list"))
         (shown (string-join defaults "; "))
         (chosen (completing-read-multiple
                  (format-prompt (concat prompt " (\"*\" for all)")
                                 (cond ((null defaults) nil)
                                       ((< (length shown) 50) shown)
                                       (t (format "%d preselected"
                                                  (length defaults)))))
                  (cons "*" (mapcar #'car alist)) nil t nil nil
                  (and defaults (string-join defaults ";")))))
    (if (member "*" chosen)
        items
      (cl-loop for (l . item) in alist
               when (member l chosen) collect item))))

(defun eglot-trx-jdtls--choose-one (prompt items label &optional default)
  "Let the user choose one of ITEMS and return it.
PROMPT and LABEL are as in `eglot-trx-jdtls--choose-many'.  DEFAULT is
the default item."
  (let* ((alist (eglot-trx-jdtls--labelled items label))
         (def (car (rassq default alist)))
         (choice (completing-read (format-prompt prompt def)
                                  (mapcar #'car alist) nil t nil nil def)))
    (cdr (assoc choice alist))))

(defun eglot-trx-jdtls--signature (name parameters)
  "Return the signature of method NAME with PARAMETERS, a vector."
  (format "%s(%s)" name (mapconcat #'identity parameters ", ")))

;;;; jdtls/semantic-tokens

(defface eglot-trx-jdtls-record
  '((t (:inherit font-lock-type-face)))
  "Face for record types (jdtls semantic tokens)."
  :group 'eglot-trx-jdtls)

(defface eglot-trx-jdtls-record-component
  '((t (:inherit font-lock-property-name-face)))
  "Face for record components (jdtls semantic tokens)."
  :group 'eglot-trx-jdtls)

(defface eglot-trx-jdtls-annotation-member
  '((t (:inherit font-lock-property-use-face)))
  "Face for annotation elements, e.g. `value' in @A(value = 1).
From jdtls semantic tokens."
  :group 'eglot-trx-jdtls)

(defface eglot-trx-jdtls-public
  '((t nil))
  "Face added to public declarations and references (jdtls semantic tokens)."
  :group 'eglot-trx-jdtls)

(defface eglot-trx-jdtls-protected
  '((t nil))
  "Face added to protected declarations and references (jdtls semantic tokens)."
  :group 'eglot-trx-jdtls)

(defface eglot-trx-jdtls-private
  '((t nil))
  "Face added to private declarations and references (jdtls semantic tokens)."
  :group 'eglot-trx-jdtls)

(defface eglot-trx-jdtls-native
  '((t nil))
  "Face added to native methods (jdtls semantic tokens)."
  :group 'eglot-trx-jdtls)

(defface eglot-trx-jdtls-generic
  '((t nil))
  "Face added to generic types and methods (jdtls semantic tokens)."
  :group 'eglot-trx-jdtls)

(defface eglot-trx-jdtls-type-argument
  '((t nil))
  "Face added to type arguments, e.g. String in List<String>.
From jdtls semantic tokens."
  :group 'eglot-trx-jdtls)

(defface eglot-trx-jdtls-import-declaration
  '((t nil))
  "Face added to names in import declarations (jdtls semantic tokens)."
  :group 'eglot-trx-jdtls)

(defface eglot-trx-jdtls-constructor
  '((t nil))
  "Face added to constructors and their calls (jdtls semantic tokens)."
  :group 'eglot-trx-jdtls)

(defconst eglot-trx-jdtls--token-types
  '(("record" . eglot-trx-jdtls-record)
    ("recordComponent" . eglot-trx-jdtls-record-component)
    ("annotationMember" . eglot-trx-jdtls-annotation-member))
  "Semantic token types of jdtls unknown to Eglot, with their faces.")

(defconst eglot-trx-jdtls--token-modifiers
  '(("public" . eglot-trx-jdtls-public)
    ("protected" . eglot-trx-jdtls-protected)
    ("private" . eglot-trx-jdtls-private)
    ("native" . eglot-trx-jdtls-native)
    ("generic" . eglot-trx-jdtls-generic)
    ("typeArgument" . eglot-trx-jdtls-type-argument)
    ("importDeclaration" . eglot-trx-jdtls-import-declaration)
    ("constructor" . eglot-trx-jdtls-constructor))
  "Semantic token modifiers of jdtls unknown to Eglot, with their faces.
Their faces change nothing by default; customize them to, e.g., dim
private members.")

(eglot-trx-define-extension jdtls/semantic-tokens
  "Fontify jdtls's extra semantic tokens (records, annotation members...)."
  :servers eglot-trx-jdtls--server-names
  :capability '(:semanticTokensProvider)
  :setup (lambda ()
           (eglot-trx-add-semtok 'jdtls/semantic-tokens
                                 eglot-trx-jdtls--token-types
                                 eglot-trx-jdtls--token-modifiers))
  :teardown (lambda () (eglot-trx-remove-semtok 'jdtls/semantic-tokens))
  :enable #'eglot-trx-semtok-refontify)

;;;; jdtls/class-files

;; jdtls refers to classes without a source file with jdt:// URIs.
;; Each URI is given a file name in a private directory, one
;; directory per URI.  Nothing is written there: visiting the file
;; fetches its source from jdtls (`find-file-not-found-functions').
;; The buffer belongs to the project of the server that gave the URI
;; (`project-find-functions'), so the server manages it, and Eglot
;; refers to it by its jdt:// URI (advice on `eglot-path-to-uri').

(cl-defstruct (eglot-trx-jdtls--class-file
               (:constructor eglot-trx-jdtls--make-class-file)
               (:copier nil))
  "A class file shown from a jdt:// URI."
  uri file server)

(defvar eglot-trx-jdtls--class-files (make-hash-table :test #'equal)
  "Class files, keyed by their URI, file name and directory.")

(defvar eglot-trx-jdtls--class-file-root nil
  "Directory holding the class file names, created when needed.")

(defun eglot-trx-jdtls--class-file-root ()
  "Return the directory holding class file names, creating it if needed."
  (unless (and eglot-trx-jdtls--class-file-root
               (file-directory-p eglot-trx-jdtls--class-file-root))
    (setq eglot-trx-jdtls--class-file-root
          (file-name-as-directory
           (file-truename (make-temp-file "eglot-trx-jdt-" t)))))
  eglot-trx-jdtls--class-file-root)

(defun eglot-trx-jdtls--delete-class-file-root ()
  "Delete the class file directory (it only holds empty directories)."
  (when (and eglot-trx-jdtls--class-file-root
             (file-directory-p eglot-trx-jdtls--class-file-root))
    (ignore-errors (delete-directory eglot-trx-jdtls--class-file-root t)))
  (setq eglot-trx-jdtls--class-file-root nil))

(defun eglot-trx-jdtls--class-file-name (uri)
  "Return the base file name for the source of the jdt URI.
E.g. String.java for jdt://contents/java.base/java.lang/String.class?..."
  (let* ((path (car (split-string uri "[?#]")))
         (name (decode-coding-string
                (url-unhex-string (file-name-nondirectory path)) 'utf-8)))
    (cond ((string-empty-p name) "Unknown.java")
          ((string-suffix-p ".class" name)
           (concat (file-name-sans-extension name) ".java"))
          (t name))))

(defun eglot-trx-jdtls--class-file-for-uri (uri)
  "Return the file name standing for the jdt URI, registering it.
The current server, if it is jdtls, is remembered as the URI's server."
  (let* ((entry (gethash uri eglot-trx-jdtls--class-files))
         (current (when-let* ((s (eglot-current-server)))
                    (and (eglot-trx-jdtls--server-p s) s))))
    (unless entry
      (let* ((dir (file-name-as-directory
                   (expand-file-name (substring (secure-hash 'sha1 uri) 0 16)
                                     (eglot-trx-jdtls--class-file-root))))
             (file (expand-file-name (eglot-trx-jdtls--class-file-name uri)
                                     dir)))
        (make-directory dir t)
        (setq entry (eglot-trx-jdtls--make-class-file :uri uri :file file))
        (dolist (key (list uri file dir))
          (puthash key entry eglot-trx-jdtls--class-files))))
    (when (and current
               (not (eq current (eglot-trx-jdtls--class-file-server entry))))
      (unless (when-let* ((s (eglot-trx-jdtls--class-file-server entry)))
                (jsonrpc-running-p s))
        (setf (eglot-trx-jdtls--class-file-server entry) current)))
    (eglot-trx-jdtls--class-file-file entry)))

(defun eglot-trx-jdtls--class-file-entry (file)
  "Return the class file entry for FILE, a file name, or nil."
  (and (stringp file)
       (file-name-absolute-p file)
       (gethash (expand-file-name file) eglot-trx-jdtls--class-files)))

(defun eglot-trx-jdtls--entry-server (entry)
  "Return a live jdtls server for class file ENTRY, or nil."
  (let ((s (eglot-trx-jdtls--class-file-server entry)))
    (if (and s (jsonrpc-running-p s))
        s
      (setf (eglot-trx-jdtls--class-file-server entry)
            (car (eglot-trx-jdtls--live-servers))))))

(defun eglot-trx-jdtls--uri-to-path (fn uri)
  "Around advice for `eglot-uri-to-path': FN converts URI.
Map jdt:// URIs to file names."
  (let ((u (if (keywordp uri) (substring (symbol-name uri) 1) uri)))
    (if (and (stringp u) (string-prefix-p "jdt:" u))
        (eglot-trx-jdtls--class-file-for-uri u)
      (funcall fn uri))))

(defun eglot-trx-jdtls--path-to-uri (fn path &rest args)
  "Around advice for `eglot-path-to-uri': FN converts PATH with ARGS.
Map class file names back to their jdt:// URI."
  (if-let* ((entry (and (stringp path)
                        (string-prefix-p (or eglot-trx-jdtls--class-file-root
                                             "\0")
                                         path)
                        (gethash path eglot-trx-jdtls--class-files))))
      (eglot-trx-jdtls--class-file-uri entry)
    (apply fn path args)))

(defun eglot-trx-jdtls--class-file-project (dir)
  "Return the project of the jdtls server of the class file in DIR.
For `project-find-functions'."
  (when-let* ((root eglot-trx-jdtls--class-file-root)
              (dir (file-name-as-directory (expand-file-name dir)))
              ((string-prefix-p root dir))
              (entry (gethash dir eglot-trx-jdtls--class-files))
              (server (eglot-trx-jdtls--entry-server entry)))
    (eglot--project server)))

(defcustom eglot-trx-jdtls-class-file-timeout 60
  "Seconds to wait for jdtls to send the source of a class file.
Decompiling a large class can take a while.  Visiting a class file
waits (\\[keyboard-quit] stops waiting); reverting its buffer does not."
  :type 'number
  :group 'eglot-trx)

(defconst eglot-trx-jdtls--no-source
  "// jdtls has no source for this class, and could not decompile it.\n"
  "The text shown for a class file without source.")

(defun eglot-trx-jdtls--class-file-request (entry)
  "Return how to ask for the source of class file ENTRY, or nil.
The value is (SERVER METHOD PARAMS EXTRACT), EXTRACT being a function
returning the text in the result; nil if there is no server."
  (when-let* ((server (eglot-trx-jdtls--entry-server entry)))
    (let ((params `(:uri ,(eglot-trx-jdtls--class-file-uri entry))))
      (if (eglot-trx-server-capable server :workspace :textDocumentContent)
          (list server :workspace/textDocumentContent params
                (lambda (result) (plist-get result :text)))
        (list server :java/classFileContents params #'identity)))))

(defun eglot-trx-jdtls--class-file-text (text)
  "Return TEXT, a class file's source from jdtls, or a note if it is empty."
  (if (and (stringp text) (not (string-empty-p text)))
      text
    eglot-trx-jdtls--no-source))

(defun eglot-trx-jdtls--class-file-contents (entry)
  "Fetch the source of class file ENTRY from its server.
Return a string, or nil if there is no server.  Wait at most
`eglot-trx-jdtls-class-file-timeout' seconds."
  (when-let* ((request (eglot-trx-jdtls--class-file-request entry)))
    (pcase-let ((`(,server ,method ,params ,extract) request))
      (eglot-trx-jdtls--class-file-text
       (funcall extract
                (eglot-trx-jdtls--request
                 server method params
                 :timeout eglot-trx-jdtls-class-file-timeout))))))

(defun eglot-trx-jdtls--visit-class-file ()
  "Insert the source of the class file being visited, if it is one.
If it cannot be fetched, insert a note saying so; reverting the buffer
tries again.  For `find-file-not-found-functions'."
  (when-let* ((entry (eglot-trx-jdtls--class-file-entry buffer-file-name)))
    (let ((text
           (condition-case err
               (eglot-trx-jdtls--class-file-contents entry)
             (error
              (let ((uri (eglot-trx-jdtls--class-file-uri entry))
                    (why (error-message-string err)))
                (message "eglot-trx: cannot fetch %s: %s" uri why)
                (format "// Could not fetch the source of this class: %s\n\
// Revert the buffer (M-x revert-buffer) to try again.\n"
                        why))))))
      (when text
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert text))
        (goto-char (point-min))
        (set-buffer-modified-p nil)
        t))))

(defun eglot-trx-jdtls--replace-class-file-text (text pos)
  "Replace the current buffer's text with TEXT, then go to POS."
  (unless (equal text (buffer-substring-no-properties (point-min) (point-max)))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert text))
    (goto-char (min pos (point-max))))
  (set-buffer-modified-p nil))

(defun eglot-trx-jdtls--revert-class-file (&rest _)
  "Fetch the source of the class file in this buffer again.
The request is asynchronous: the buffer keeps its text until the
source arrives.  For `revert-buffer-function'."
  (let* ((entry (or (eglot-trx-jdtls--class-file-entry buffer-file-name)
                    (user-error "Not a class file buffer")))
         (request (or (eglot-trx-jdtls--class-file-request entry)
                      (user-error "No jdtls server to fetch the class from")))
         (buffer (current-buffer))
         (pos (point))
         (name (buffer-name)))
    (pcase-let ((`(,server ,method ,params ,extract) request))
      (message "eglot-trx: fetching the source of %s..." name)
      (jsonrpc-async-request
       server method params
       :success-fn
       (lambda (result)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (eglot-trx-jdtls--replace-class-file-text
              (eglot-trx-jdtls--class-file-text (funcall extract result))
              pos)))
         (message "eglot-trx: fetching the source of %s...done" name))
       :error-fn
       (lambda (err)
         (message "eglot-trx: cannot fetch the source of %s: %s"
                  name (plist-get err :message)))
       :timeout-fn
       (lambda ()
         (message "eglot-trx: no source for %s after %ss"
                  name eglot-trx-jdtls-class-file-timeout))
       :timeout eglot-trx-jdtls-class-file-timeout))))

(defun eglot-trx-jdtls--setup-class-file-buffer ()
  "Make a class file buffer read-only and revertible.
For `find-file-hook'."
  (when (eglot-trx-jdtls--class-file-entry buffer-file-name)
    (setq buffer-read-only t)
    (setq-local revert-buffer-function #'eglot-trx-jdtls--revert-class-file)
    (setq-local buffer-auto-save-file-name nil)))

(defun eglot-trx-jdtls--class-files-setup ()
  "Install the hooks and advice that show jdt:// URIs."
  (advice-add 'eglot-uri-to-path :around #'eglot-trx-jdtls--uri-to-path)
  (advice-add 'eglot-path-to-uri :around #'eglot-trx-jdtls--path-to-uri)
  (add-hook 'project-find-functions #'eglot-trx-jdtls--class-file-project -90)
  (add-hook 'find-file-not-found-functions #'eglot-trx-jdtls--visit-class-file)
  (add-hook 'find-file-hook #'eglot-trx-jdtls--setup-class-file-buffer)
  (add-hook 'kill-emacs-hook #'eglot-trx-jdtls--delete-class-file-root))

(defun eglot-trx-jdtls--class-files-teardown ()
  "Undo `eglot-trx-jdtls--class-files-setup'."
  (advice-remove 'eglot-uri-to-path #'eglot-trx-jdtls--uri-to-path)
  (advice-remove 'eglot-path-to-uri #'eglot-trx-jdtls--path-to-uri)
  (remove-hook 'project-find-functions #'eglot-trx-jdtls--class-file-project)
  (remove-hook 'find-file-not-found-functions
               #'eglot-trx-jdtls--visit-class-file)
  (remove-hook 'find-file-hook #'eglot-trx-jdtls--setup-class-file-buffer))

(eglot-trx-define-extension jdtls/class-files
  "Visit classes of the JDK and libraries (jdt:// URIs) in managed buffers."
  :servers eglot-trx-jdtls--server-names
  :init-options
  (lambda (server)
    (when (eglot-trx-jdtls--server-p server)
      '(:extendedClientCapabilities (:classFileContentsSupport t))))
  :setup #'eglot-trx-jdtls--class-files-setup
  :teardown #'eglot-trx-jdtls--class-files-teardown)

;;;; jdtls/code-lens

(defcustom eglot-trx-jdtls-references-code-lens t
  "If non-nil, jdtls shows how many references declarations have.
Takes effect when jdtls starts, with the `jdtls/code-lens' extension."
  :type 'boolean
  :group 'eglot-trx-jdtls)

(defcustom eglot-trx-jdtls-implementations-code-lens "all"
  "Which declarations jdtls shows the number of implementations of.
Takes effect when jdtls starts, with the `jdtls/code-lens' extension."
  :type '(choice (const :tag "None" "none")
                 (const :tag "Types" "types")
                 (const :tag "Methods" "methods")
                 (const :tag "Types and methods" "all"))
  :group 'eglot-trx-jdtls)

(defun eglot-trx-jdtls--show-references (_server args)
  "Handle java.show.references: ARGS is (URI POSITION LOCATIONS)."
  (eglot-trx-show-locations (nth 2 args) "reference"))

(defun eglot-trx-jdtls--show-implementations (_server args)
  "Handle java.show.implementations: ARGS is (URI POSITION LOCATIONS)."
  (eglot-trx-show-locations (nth 2 args) "implementation"))

(defconst eglot-trx-jdtls--code-lens-commands
  '(("java.show.references" . eglot-trx-jdtls--show-references)
    ("java.show.implementations" . eglot-trx-jdtls--show-implementations))
  "Client-side commands of jdtls code lenses.")

(eglot-trx-define-extension jdtls/code-lens
  "References and implementations lenses (needs the `code-lens' extension)."
  :servers eglot-trx-jdtls--server-names
  :init-options
  (lambda (server)
    (when (eglot-trx-jdtls--server-p server)
      `(:settings
        (:java
         (:referencesCodeLens
          (:enabled ,(if eglot-trx-jdtls-references-code-lens t :json-false))
          :implementationCodeLens ,eglot-trx-jdtls-implementations-code-lens)))))
  :setup (lambda ()
           (pcase-dolist (`(,name . ,fn) eglot-trx-jdtls--code-lens-commands)
             (eglot-trx-add-client-command name fn)))
  :teardown (lambda ()
              (dolist (c eglot-trx-jdtls--code-lens-commands)
                (eglot-trx-remove-client-command (car c)))))

;;;; jdtls/prompts

;; Server requests and notifications running client commands.

(defun eglot-trx-jdtls--client-command (command)
  "Return the function implementing the client COMMAND, or nil."
  (alist-get command eglot-trx--client-commands nil nil #'equal))

(cl-defmethod eglot-handle-request
  (server (_method (eql workspace/executeClientCommand)) &key command arguments)
  "Run the client COMMAND with ARGUMENTS for SERVER; return its result.
Commands not implemented by eglot-trx return null."
  (when-let* ((fn (eglot-trx-jdtls--client-command command)))
    (funcall fn server (append arguments nil))))

(cl-defmethod eglot-handle-notification
  (server (_method (eql workspace/notify)) &key command arguments)
  "Run the client COMMAND with ARGUMENTS for SERVER, if implemented."
  (when-let* ((fn (eglot-trx-jdtls--client-command command)))
    (funcall fn server (append arguments nil))))

;; Generating code.

(defun eglot-trx-jdtls--override-methods (server args)
  "Handle java.action.overrideMethodsPrompt for SERVER.
ARGS is (CODE-ACTION-PARAMS)."
  (let* ((params (car args))
         (res (eglot-trx-jdtls--request server :java/listOverridableMethods
                                        params))
         (methods (sort (append (plist-get res :methods) nil)
                        :key (lambda (m)
                               (list (plist-get m :declaringClass)
                                     (plist-get m :name)
                                     (length (plist-get m :parameters)))))))
    (unless methods
      (user-error "No overridable methods found in the super types"))
    (when-let* ((chosen (eglot-trx-jdtls--choose-many
                         (format "Override/implement in %s"
                                 (plist-get res :type))
                         methods
                         (lambda (m)
                           (format "%s  %s %s"
                                   (eglot-trx-jdtls--signature
                                    (plist-get m :name)
                                    (plist-get m :parameters))
                                   (plist-get m :declaringClassType)
                                   (plist-get m :declaringClass)))
                         (lambda (m) (eq t (plist-get m :unimplemented))))))
      (eglot-trx-jdtls--apply-edit
       server
       (eglot-trx-jdtls--request server :java/addOverridableMethods
                                 `(:context ,params
                                   :overridableMethods ,(vconcat chosen)))))))

(defun eglot-trx-jdtls--field-label (field)
  "Return the label of FIELD, a VariableBinding."
  (format (if (eq (plist-get field :isField) :json-false) "%s(): %s" "%s: %s")
          (plist-get field :name) (plist-get field :type)))

(defun eglot-trx-jdtls--hash-code-equals (server args)
  "Handle java.action.hashCodeEqualsPrompt for SERVER.
ARGS is (CODE-ACTION-PARAMS)."
  (let* ((params (car args))
         (res (eglot-trx-jdtls--request server :java/checkHashCodeEqualsStatus
                                        params))
         (existing (append (plist-get res :existingMethods) nil))
         (fields (append (plist-get res :fields) nil)))
    (unless fields
      (user-error "Cannot generate hashCode() and equals() for %s"
                  (plist-get res :type)))
    (when (or (null existing)
              (y-or-n-p (format "%s already in %s; regenerate? "
                                (string-join existing " and ")
                                (plist-get res :type))))
      (when-let* ((chosen (eglot-trx-jdtls--choose-many
                           "Fields to compare" fields
                           #'eglot-trx-jdtls--field-label #'always)))
        (eglot-trx-jdtls--apply-edit
         server
         (eglot-trx-jdtls--request server :java/generateHashCodeEquals
                                   `(:context ,params
                                     :fields ,(vconcat chosen)
                                     :regenerate ,(if existing t :json-false))))))))

(defun eglot-trx-jdtls--to-string (server args)
  "Handle java.action.generateToStringPrompt for SERVER.
ARGS is (CODE-ACTION-PARAMS)."
  (let* ((params (car args))
         (res (eglot-trx-jdtls--request server :java/checkToStringStatus
                                        params))
         (fields (append (plist-get res :fields) nil)))
    (when (and res
               (or (not (eq t (plist-get res :exists)))
                   (y-or-n-p (format "Replace the toString() of %s? "
                                     (plist-get res :type)))))
      (let ((chosen (and fields
                         (eglot-trx-jdtls--choose-many
                          "Members to show" fields
                          #'eglot-trx-jdtls--field-label
                          (lambda (f) (eq t (plist-get f :isSelected)))))))
        (eglot-trx-jdtls--apply-edit
         server
         (eglot-trx-jdtls--request server :java/generateToString
                                   `(:context ,params
                                     :fields ,(vconcat chosen))))))))

(defun eglot-trx-jdtls--accessors (server args)
  "Handle java.action.generateAccessorsPrompt for SERVER.
ARGS is (ACCESSOR-CODE-ACTION-PARAMS)."
  (let* ((params (car args))
         (accessors (append (eglot-trx-jdtls--request
                             server :java/resolveUnimplementedAccessors params)
                            nil))
         (what (pcase (plist-get params :kind)
                 (0 "getters") (1 "setters") (_ "getters and setters"))))
    (unless accessors (user-error "No %s to generate" what))
    (when-let* ((chosen (eglot-trx-jdtls--choose-many
                         (format "Fields to generate %s for" what)
                         accessors
                         (lambda (a)
                           (format "%s: %s" (plist-get a :fieldName)
                                   (plist-get a :typeName)))
                         #'always)))
      (eglot-trx-jdtls--apply-edit
       server
       (eglot-trx-jdtls--request server :java/generateAccessors
                                 `(:context ,params
                                   :accessors ,(vconcat chosen)))))))

(defun eglot-trx-jdtls--constructors (server args)
  "Handle java.action.generateConstructorsPrompt for SERVER.
ARGS is (CODE-ACTION-PARAMS)."
  (let* ((params (car args))
         (res (eglot-trx-jdtls--request server :java/checkConstructorsStatus
                                        params))
         (constructors (append (plist-get res :constructors) nil))
         (fields (append (plist-get res :fields) nil)))
    (unless constructors (user-error "No constructors to generate"))
    (when (cdr constructors)
      (setq constructors
            (or (eglot-trx-jdtls--choose-many
                 "Super class constructors" constructors
                 (lambda (c) (eglot-trx-jdtls--signature
                              (plist-get c :name) (plist-get c :parameters)))
                 #'always)
                (user-error "No constructor chosen"))))
    (let ((chosen (and fields
                       (eglot-trx-jdtls--choose-many
                        "Fields to initialize" fields
                        #'eglot-trx-jdtls--field-label
                        (lambda (f) (eq t (plist-get f :isSelected)))))))
      (eglot-trx-jdtls--apply-edit
       server
       (eglot-trx-jdtls--request server :java/generateConstructors
                                 `(:context ,params
                                   :constructors ,(vconcat constructors)
                                   :fields ,(vconcat chosen)))))))

(defun eglot-trx-jdtls--delegate-methods (server args)
  "Handle java.action.generateDelegateMethodsPrompt for SERVER.
ARGS is (CODE-ACTION-PARAMS)."
  (let* ((params (car args))
         (res (eglot-trx-jdtls--request server :java/checkDelegateMethodsStatus
                                        params))
         (fields (append (plist-get res :delegateFields) nil))
         (field (if (cdr fields)
                    (eglot-trx-jdtls--choose-one
                     "Delegate to field" fields
                     (lambda (f) (eglot-trx-jdtls--field-label
                                  (plist-get f :field))))
                  (car fields)))
         (methods (append (plist-get field :delegateMethods) nil)))
    (unless methods
      (user-error "All delegatable methods are already implemented"))
    (when-let* ((name (plist-get (plist-get field :field) :name))
                (chosen (eglot-trx-jdtls--choose-many
                         (format "Methods of %s to delegate" name) methods
                         (lambda (m) (eglot-trx-jdtls--signature
                                      (concat name "." (plist-get m :name))
                                      (plist-get m :parameters))))))
      (eglot-trx-jdtls--apply-edit
       server
       (eglot-trx-jdtls--request
        server :java/generateDelegateMethods
        `(:context ,params
          :delegateEntries
          ,(vconcat (mapcar (lambda (m) `(:field ,(plist-get field :field)
                                          :delegateMethod ,m))
                            chosen))))))))

(defun eglot-trx-jdtls--choose-imports (_server args)
  "Handle java.action.organizeImports.chooseImports.
ARGS is (URI SELECTIONS RESTORE-EXISTING).  Return the chosen
ImportCandidates, one per selection; quitting skips the remaining
selections."
  (let ((selections (append (nth 1 args) nil))
        (chosen nil))
    (catch 'done
      (cl-loop
       for selection in selections
       for i from 1
       for candidates = (append (plist-get selection :candidates) nil)
       for fqn = (plist-get (car candidates) :fullyQualifiedName)
       for name = (car (last (split-string (or fqn "") "\\.")))
       do (push (condition-case nil
                    (eglot-trx-jdtls--choose-one
                     (format "[%d/%d] Import %s, line %d" i (length selections)
                             name
                             (1+ (or (plist-get (plist-get (plist-get selection :range)
                                                           :start)
                                                :line)
                                     0)))
                     candidates
                     (lambda (c) (plist-get c :fullyQualifiedName))
                     (car candidates))
                  (quit (throw 'done nil)))
                chosen)))
    (vconcat (nreverse chosen))))

;; Refactoring.

(defun eglot-trx-jdtls--offset-to-point (offset)
  "Return the position OFFSET UTF-16 code units into the buffer.
The buffer is widened first.  An OFFSET inside a character outside the
BMP gives the position after it; one past the end gives `point-max'."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (while (and (> offset 0) (not (eobp)))
        ;; Characters in the BMP are one code unit: skip them in one go.
        (setq offset (- offset (skip-chars-forward
                                "\u0000-\uFFFF"
                                (min (point-max) (+ (point) offset)))))
        (when (and (> offset 0) (not (eobp)))
          ;; Stopped before the limit, so at a character outside the
          ;; BMP: two code units.
          (setq offset (- offset 2))
          (forward-char)))
      (point))))

(defun eglot-trx-jdtls--rename (_server args)
  "Handle java.action.rename: rename the symbol at a position.
ARGS is (RENAME-POSITION), with :uri, :offset and :length."
  (let* ((pos (car args))
         (buffer (find-file-noselect
                  (eglot-uri-to-path (plist-get pos :uri)))))
    (pop-to-buffer buffer)
    (goto-char (eglot-trx-jdtls--offset-to-point (plist-get pos :offset)))
    (call-interactively #'eglot-rename)))

(defun eglot-trx-jdtls--apply-refactor-edit (server res)
  "Apply RES, a RefactorWorkspaceEdit from SERVER.  Return RES."
  (when-let* ((err (plist-get res :errorMessage)))
    (user-error "jdtls: %s" err))
  (eglot-trx-jdtls--apply-edit server (plist-get res :edit))
  (when-let* ((command (plist-get res :command)))
    (eglot-execute server command))
  res)

(defun eglot-trx-jdtls--refactor (server command params &optional arguments)
  "Run the jdtls refactoring COMMAND with PARAMS and ARGUMENTS on SERVER.
PARAMS is CodeActionParams; ARGUMENTS a list.  Return the
RefactorWorkspaceEdit, after applying it."
  (eglot-trx-jdtls--apply-refactor-edit
   server
   (eglot-trx-jdtls--request server :java/getRefactorEdit
                             `(:command ,command
                               :context ,params
                               :options ,(eglot-trx-formatting-options)
                               :commandArguments ,(vconcat arguments)))))

(defun eglot-trx-jdtls--package-label (node)
  "Return the label of the package NODE, a move destination."
  (format "%s%s  %s" (if (eq t (plist-get node :isParentOfSelectedFile)) "* " "")
          (plist-get node :displayName)
          (or (plist-get node :path) "")))

(defun eglot-trx-jdtls--choose-package (prompt nodes)
  "Let the user choose one of the package NODES, with PROMPT."
  (eglot-trx-jdtls--choose-one
   prompt nodes #'eglot-trx-jdtls--package-label
   (cl-find-if (lambda (n) (eq t (plist-get n :isParentOfSelectedFile)))
               nodes)))

(defun eglot-trx-jdtls--visit-created-file (edit)
  "Visit the first file that the WorkspaceEdit EDIT creates, if any."
  (when-let* ((create (cl-find-if (lambda (c) (equal (plist-get c :kind) "create"))
                                  (plist-get edit :documentChanges))))
    (find-file (eglot-uri-to-path (plist-get create :uri)))))

(defun eglot-trx-jdtls--extract-interface (server params)
  "Extract an interface from the type at PARAMS, a CodeActionParams.
SERVER is jdtls."
  (let* ((res (eglot-trx-jdtls--request server :java/checkExtractInterfaceStatus
                                        params))
         (type (plist-get res :subTypeName))
         (members (or (eglot-trx-jdtls--choose-many
                       "Members to declare in the interface"
                       (append (plist-get res :members) nil)
                       (lambda (m)
                         (format "%s: %s"
                                 (if (plist-get m :parameters)
                                     (eglot-trx-jdtls--signature
                                      (plist-get m :name)
                                      (plist-get m :parameters))
                                   (plist-get m :name))
                                 (plist-get m :typeName))))
                      (user-error "No members chosen")))
         (name (read-string (format-prompt "Interface name" (concat "I" type))
                            nil nil (concat "I" type)))
         (package (eglot-trx-jdtls--choose-package
                   "Package of the interface"
                   (append (plist-get (plist-get res :destinationResponse)
                                      :destinations)
                           nil))))
    (eglot-trx-jdtls--visit-created-file
     (plist-get (eglot-trx-jdtls--refactor
                 server "extractInterface" params
                 (list (vconcat (mapcar (lambda (m) (plist-get m :handleIdentifier))
                                        members))
                       name package))
                :edit))))

(defun eglot-trx-jdtls--move (server params)
  "Ask SERVER to make the move described by PARAMS, and apply it."
  (eglot-trx-jdtls--apply-refactor-edit
   server (eglot-trx-jdtls--request server :java/move params)))

(defun eglot-trx-jdtls--move-destinations (server params what)
  "Return the destinations SERVER offers for the move PARAMS, a list.
WHAT describes the thing moved, for errors."
  (let ((res (eglot-trx-jdtls--request server :java/getMoveDestinations
                                       params)))
    (when-let* ((err (plist-get res :errorMessage)))
      (user-error "jdtls: %s" err))
    (or (append (plist-get res :destinations) nil)
        (user-error "Nowhere to move %s to" what))))

(defun eglot-trx-jdtls--save-edited-buffers (edit)
  "Save the buffers that the WorkspaceEdit EDIT changed."
  (let ((uris (append (mapcar (lambda (c)
                                (or (plist-get c :newUri)
                                    (plist-get (plist-get c :textDocument) :uri)
                                    (plist-get c :uri)))
                              (plist-get edit :documentChanges))
                      (cl-loop for (uri _) on (plist-get edit :changes) by #'cddr
                               collect (substring (symbol-name uri) 1)))))
    (dolist (uri (delete-dups (delq nil uris)))
      (when-let* ((buffer (find-buffer-visiting (eglot-uri-to-path uri))))
        (with-current-buffer buffer
          (when (buffer-modified-p) (save-buffer)))))))

(defun eglot-trx-jdtls--move-file (server info)
  "Move the file of INFO (a plist with :uri) to another package.
SERVER is jdtls."
  (let* ((uri (plist-get info :uri))
         (package (eglot-trx-jdtls--choose-package
                   (format "Move %s to package"
                           (file-name-nondirectory (eglot-uri-to-path uri)))
                   (eglot-trx-jdtls--move-destinations
                    server `(:moveKind "moveResource" :sourceUris [,uri]
                             :params nil)
                    "the file")))
         (res (eglot-trx-jdtls--move
               server `(:moveKind "moveResource" :sourceUris [,uri] :params nil
                        :destination ,package :updateReferences t))))
    (eglot-trx-jdtls--save-edited-buffers (plist-get res :edit))))

(defun eglot-trx-jdtls--choose-class (server prompt project exclude)
  "Let the user choose a class of PROJECT with PROMPT, as SymbolInformation.
Classes whose qualified names are in EXCLUDE are not offered.  SERVER
is jdtls."
  (let ((classes (cl-remove-if
                  (lambda (s)
                    (member (if (plist-get s :containerName)
                                (concat (plist-get s :containerName) "."
                                        (plist-get s :name))
                              (plist-get s :name))
                            exclude))
                  (append (eglot-trx-jdtls--request
                           server :java/searchSymbols
                           `(:query "*" :projectName ,project :sourceOnly t))
                          nil))))
    (unless classes (user-error "No classes found"))
    (eglot-trx-jdtls--choose-one
     prompt (sort classes :key (lambda (s) (plist-get s :name)))
     (lambda (s) (format "%s  %s" (plist-get s :name)
                         (or (plist-get s :containerName) ""))))))

(defun eglot-trx-jdtls--move-instance-method (server params info)
  "Move the instance method at PARAMS (CodeActionParams) to another class.
INFO describes the method; SERVER is jdtls."
  (let* ((uri (plist-get (plist-get params :textDocument) :uri))
         (request `(:moveKind "moveInstanceMethod" :sourceUris [,uri]
                    :params ,params))
         (destination (eglot-trx-jdtls--choose-one
                       (format "Move %s to" (or (plist-get info :displayName)
                                                "method"))
                       (eglot-trx-jdtls--move-destinations server request
                                                           "the method")
                       (lambda (d)
                         (format "%s %s  (%s)" (plist-get d :type)
                                 (plist-get d :name)
                                 (if (eq t (plist-get d :isField))
                                     "field" "parameter"))))))
    (eglot-trx-jdtls--move server `(,@request :destination ,destination))))

(defun eglot-trx-jdtls--move-static-member (server params info)
  "Move the static member at PARAMS (CodeActionParams) to another class.
INFO describes the member; SERVER is jdtls."
  (let* ((enclosing (plist-get info :enclosingTypeName))
         (exclude (and enclosing
                       (cons enclosing
                             ;; Types (55), enums (71), annotations (81).
                             (and (memq (plist-get info :memberType) '(55 71 81))
                                  (list (concat enclosing "."
                                                (plist-get info :displayName)))))))
         (class (eglot-trx-jdtls--choose-class
                 server (format "Move %s to class"
                                (or (plist-get info :displayName) "member"))
                 (plist-get info :projectName) exclude)))
    (eglot-trx-jdtls--move
     server `(:moveKind "moveStaticMember"
              :sourceUris [,(plist-get (plist-get params :textDocument) :uri)]
              :params ,params :destination ,class))))

(defun eglot-trx-jdtls--move-type (server params info)
  "Move the type at PARAMS (CodeActionParams) to a new file or a class.
INFO describes the type; SERVER is jdtls."
  (let* ((name (plist-get info :displayName))
         (kinds (append (plist-get info :supportedDestinationKinds) nil))
         (kind (eglot-trx-jdtls--choose-one
                (format "Move type %s to" name) kinds
                (lambda (k) (if (equal k "newFile") "a new file" "another class"))))
         (uri (plist-get (plist-get params :textDocument) :uri)))
    (if (equal kind "newFile")
        (eglot-trx-jdtls--move server `(:moveKind "moveTypeToNewFile"
                                        :sourceUris [,uri] :params ,params))
      (let* ((enclosing (plist-get info :enclosingTypeName))
             (class (eglot-trx-jdtls--choose-class
                     server (format "Move %s to class" name)
                     (plist-get info :projectName)
                     (and enclosing
                          (list enclosing (concat enclosing "." name))))))
        (eglot-trx-jdtls--move server `(:moveKind "moveTypeToClass"
                                        :sourceUris [,uri] :params ,params
                                        :destination ,class))))))

(defconst eglot-trx-jdtls--inferred-refactorings
  '("extractMethod" "extractVariable" "extractVariableAllOccurrence"
    "extractConstant" "extractField")
  "Refactorings of an expression that jdtls finds when nothing is selected.")

(defun eglot-trx-jdtls--empty-range-p (range)
  "Non-nil if the LSP RANGE is empty."
  (equal (plist-get range :start) (plist-get range :end)))

(defun eglot-trx-jdtls--choose-scope (scopes)
  "Return where to initialize an extracted field, one of SCOPES, or nil."
  (when scopes
    (if (cdr scopes)
        (eglot-trx-jdtls--choose-one "Initialize the field in" scopes #'identity)
      (car scopes))))

(defun eglot-trx-jdtls--refactor-arguments (server command params info)
  "Return the arguments of the refactoring COMMAND at PARAMS, a list.
INFO is the command's description; SERVER is jdtls.  With nothing
selected, ask which expression around point to refactor."
  (cond
   ((and (member command eglot-trx-jdtls--inferred-refactorings)
         (eglot-trx-jdtls--empty-range-p (plist-get params :range)))
    (let* ((expressions (append (eglot-trx-jdtls--request
                                 server :java/inferSelection
                                 `(:command ,command :context ,params))
                                nil))
           (expression (if (cdr expressions)
                           (eglot-trx-jdtls--choose-one
                            "Expression" expressions
                            (lambda (e) (plist-get e :name)))
                         (or (car expressions)
                             (user-error "No expression to refactor here"))))
           (scope (and (equal command "extractField")
                       (eglot-trx-jdtls--choose-scope
                        (append (plist-get expression :params) nil)))))
      (append (and scope (list scope)) (list expression))))
   ((member command '("extractField" "convertVariableToField"))
    (when-let* ((scope (eglot-trx-jdtls--choose-scope
                        (append (plist-get info :initializedScopes) nil))))
      (list scope)))
   ((equal command "changeSignature")
    (user-error "Changing method signatures is not supported"))))

(defun eglot-trx-jdtls--apply-refactoring (server args)
  "Handle java.action.applyRefactoringCommand for SERVER.
ARGS is (COMMAND CODE-ACTION-PARAMS INFO)."
  (pcase-let ((`(,command ,params ,info) args))
    (pcase command
      ("extractInterface" (eglot-trx-jdtls--extract-interface server params))
      ("moveFile" (eglot-trx-jdtls--move-file server info))
      ("moveInstanceMethod"
       (eglot-trx-jdtls--move-instance-method server params info))
      ("moveStaticMember"
       (eglot-trx-jdtls--move-static-member server params info))
      ("moveType" (eglot-trx-jdtls--move-type server params info))
      (_ (eglot-trx-jdtls--refactor
          server command params
          (eglot-trx-jdtls--refactor-arguments server command params info))))))

(defconst eglot-trx-jdtls--prompt-commands
  '(("java.action.overrideMethodsPrompt" . eglot-trx-jdtls--override-methods)
    ("java.action.hashCodeEqualsPrompt" . eglot-trx-jdtls--hash-code-equals)
    ("java.action.generateToStringPrompt" . eglot-trx-jdtls--to-string)
    ("java.action.generateAccessorsPrompt" . eglot-trx-jdtls--accessors)
    ("java.action.generateConstructorsPrompt" . eglot-trx-jdtls--constructors)
    ("java.action.generateDelegateMethodsPrompt"
     . eglot-trx-jdtls--delegate-methods)
    ("java.action.organizeImports.chooseImports"
     . eglot-trx-jdtls--choose-imports)
    ("java.action.rename" . eglot-trx-jdtls--rename)
    ("java.action.applyRefactoringCommand"
     . eglot-trx-jdtls--apply-refactoring))
  "Client-side commands of jdtls's interactive code actions.")

(defconst eglot-trx-jdtls--prompt-capabilities
  '(:overrideMethodsPromptSupport t
    :hashCodeEqualsPromptSupport t
    :generateToStringPromptSupport t
    :advancedGenerateAccessorsSupport t
    :generateConstructorsPromptSupport t
    :generateDelegateMethodsPromptSupport t
    :advancedOrganizeImportsSupport t
    :executeClientCommandSupport t
    :extractInterfaceSupport t
    :advancedExtractRefactoringSupport t
    :inferSelectionSupport ["extractMethod" "extractVariable" "extractField"]
    :moveRefactoringSupport t)
  "Capabilities announcing `eglot-trx-jdtls--prompt-commands' to jdtls.
They go in the extendedClientCapabilities initialization option.")

(eglot-trx-define-extension jdtls/prompts
  "Generate constructors, toString()..., choose imports, extract interface, move."
  :servers eglot-trx-jdtls--server-names
  :init-options
  (lambda (server)
    (when (eglot-trx-jdtls--server-p server)
      `(:extendedClientCapabilities ,eglot-trx-jdtls--prompt-capabilities)))
  :setup (lambda ()
           (pcase-dolist (`(,name . ,fn) eglot-trx-jdtls--prompt-commands)
             (eglot-trx-add-client-command name fn)))
  :teardown (lambda ()
              (dolist (c eglot-trx-jdtls--prompt-commands)
                (eglot-trx-remove-client-command (car c)))))

;;;; jdtls/status

(defvar eglot-trx-jdtls--status (make-hash-table :test #'eq :weakness 'key)
  "The state of each jdtls server, from its language/status notifications.
A plist with :ready (t once the server has started), :message (the
last progress message), :error and :project (\"OK\" or \"WARNING\").")

(cl-defmethod eglot-handle-notification
  (server (_method (eql language/status)) &key type message &allow-other-keys)
  "Record the status of SERVER: its TYPE and MESSAGE."
  (let* ((old (gethash server eglot-trx-jdtls--status))
         (status (copy-sequence old)))
    (pcase type
      ((or "Started" "ServiceReady")
       (setq status (plist-put status :ready t)))
      ("Starting" (setq status (plist-put status :message message)))
      ("Error"
       (setq status (plist-put status :error message))
       (message "jdtls: %s" message))
      ("ProjectStatus" (setq status (plist-put status :project message))))
    (puthash server status eglot-trx-jdtls--status)
    ;; jdtls sends many of these while it starts; only redraw when
    ;; what the mode line shows changes.
    (unless (equal-including-properties
             (eglot-trx-jdtls--status-string old)
             (eglot-trx-jdtls--status-string status))
      (eglot-trx-update-server-mode-lines server))))

(cl-defmethod eglot-handle-notification
  (_server (_method (eql language/eventNotification)) &rest _)
  "Ignore jdtls's events (projects imported, classpath updated...).")

(defun eglot-trx-jdtls--status-string (status)
  "Return the mode line string for STATUS, a plist from language/status."
  (let ((message (plist-get status :message)))
    (cond ((plist-get status :error)
           (propertize "jdtls:error" 'face 'error
                       'help-echo (plist-get status :error)))
          ((equal (plist-get status :project) "WARNING")
           (propertize "jdtls:warning" 'face 'warning
                       'help-echo "The build configuration of a project \
has problems; see the diagnostics of its build files"))
          ((and status (not (plist-get status :ready)))
           (propertize (if (and message (string-match "\\`[0-9]+%" message))
                           (concat "jdtls:" (match-string 0 message))
                         "jdtls:starting")
                       'face 'shadow
                       'help-echo (or message "jdtls is starting")))
          (t ""))))

(defvar eglot-trx-jdtls-mode-line
  '(:eval (when-let* ((server (eglot-current-server))
                      ((eglot-trx-active-p 'jdtls/status)))
            (eglot-trx-jdtls--status-string
             (gethash server eglot-trx-jdtls--status))))
  "Mode line construct showing jdtls's status.
Added to `eglot-mode-line-format' in buffers where the `jdtls/status'
extension is active.")
(put 'eglot-trx-jdtls-mode-line 'risky-local-variable t)

(defun eglot-trx-jdtls-ready-p (&optional server)
  "Non-nil if SERVER (default: the current one) has finished starting."
  (when-let* ((server (or server (eglot-current-server))))
    (plist-get (gethash server eglot-trx-jdtls--status) :ready)))

(defun eglot-trx-jdtls--status-enable ()
  "Show jdtls's status in this buffer's mode line."
  (unless (memq 'eglot-trx-jdtls-mode-line eglot-mode-line-format)
    (setq-local eglot-mode-line-format
                (append eglot-mode-line-format '(eglot-trx-jdtls-mode-line)))))

(defun eglot-trx-jdtls--status-disable ()
  "Undo `eglot-trx-jdtls--status-enable'."
  (when (local-variable-p 'eglot-mode-line-format)
    (setq-local eglot-mode-line-format
                (remq 'eglot-trx-jdtls-mode-line eglot-mode-line-format))))

(eglot-trx-define-extension jdtls/status
  "Show in the mode line when jdtls is starting or has a problem."
  :servers eglot-trx-jdtls--server-names
  :enable #'eglot-trx-jdtls--status-enable
  :disable #'eglot-trx-jdtls--status-disable)

;;;; jdtls/commands

(defun eglot-trx-jdtls-build-workspace (&optional full)
  "Build the workspace incrementally; with prefix argument FULL, rebuild all."
  (interactive "P")
  (let ((server (eglot-trx-jdtls--server 'jdtls/commands)))
    (message "jdtls: building...")
    (jsonrpc-async-request
     server :java/buildWorkspace (if full t :json-false)
     :success-fn
     (lambda (status)
       (message "jdtls: build %s"
                (pcase status
                  (0 "failed") (1 "succeeded") (2 "finished with errors")
                  (3 "cancelled") (_ (format "status %s" status)))))
     :error-fn (lambda (err)
                 (message "jdtls: build failed: %s" (plist-get err :message))))))

(defun eglot-trx-jdtls-reload-project (&optional all)
  "Reload the build configuration (pom.xml...) of the current project.
With prefix argument ALL, reload every project of the workspace."
  (interactive "P")
  (let ((server (eglot-trx-jdtls--server 'jdtls/commands)))
    (if all
        (jsonrpc-notify
         server :java/projectConfigurationsUpdate
         `(:identifiers
           ,(vconcat (mapcar (lambda (uri) `(:uri ,uri))
                             (eglot-trx-jdtls--execute-command
                              server "java.project.getAll")))))
      (jsonrpc-notify server :java/projectConfigurationUpdate
                      `(:uri ,(eglot-trx-jdtls--buffer-uri))))
    (message "jdtls: reloading %s" (if all "all projects" "the project"))))

(defun eglot-trx-jdtls--classpath (server uri scope)
  "Return SERVER's classpath of the project of URI for SCOPE.
SCOPE is \"runtime\" or \"test\".  The result is a plist with
:classpaths and :modulepaths."
  (eglot-trx-jdtls--execute-command
   server "java.project.getClasspaths" uri
   (json-serialize `(:scope ,scope))))

(defun eglot-trx-jdtls-copy-classpath (&optional test)
  "Copy the runtime classpath of the current project to the kill ring.
With prefix argument TEST, copy the test classpath.  Module path
entries are included."
  (interactive "P")
  (let* ((server (eglot-trx-jdtls--server 'jdtls/commands))
         (res (eglot-trx-jdtls--classpath server (eglot-trx-jdtls--buffer-uri)
                                          (if test "test" "runtime")))
         (entries (append (plist-get res :classpaths)
                          (plist-get res :modulepaths)
                          nil)))
    (kill-new (string-join entries path-separator))
    (message "Copied the %s classpath (%d entries)"
             (if test "test" "runtime") (length entries))))

(defun eglot-trx-jdtls-super-implementation ()
  "Go to the method that the method at point overrides or implements."
  (interactive)
  (eglot-trx-require-active 'jdtls/commands)
  (eglot-trx-show-locations
   (eglot-trx-jdtls--request (eglot--current-server-or-lose) :java/findLinks
                             `(:type "superImplementation"
                               :position ,(eglot--TextDocumentPositionParams)))
   "super implementation"))

(defun eglot-trx-jdtls-project-info ()
  "Describe jdtls's view of the projects: source paths, JDKs, classpath."
  (interactive)
  (let* ((server (eglot-trx-jdtls--server 'jdtls/commands))
         (uri (ignore-errors (eglot-trx-jdtls--buffer-uri)))
         (projects (eglot-trx-jdtls--execute-command server "java.project.getAll"))
         (sources (plist-get (eglot-trx-jdtls--execute-command
                              server "java.project.listSourcePaths")
                             :data))
         (jdks (eglot-trx-jdtls--execute-command server "java.vm.getAllInstalls"))
         (info (eglot-trx-jdtls--execute-command server "java.getTroubleshootingInfo"))
         (classpath (and uri (ignore-errors
                               (eglot-trx-jdtls--classpath server uri "runtime")))))
    (with-help-window "*jdtls project info*"
      (princ (format "Server: %s %s\n\nProjects:\n"
                     (eglot-trx-server-name server)
                     (or (plist-get (eglot--server-info server) :version) "")))
      (seq-doseq (p projects) (princ (format "  %s\n" p)))
      (princ "\nSource paths:\n")
      (seq-doseq (s sources)
        (princ (format "  %s  (%s, %s)\n" (plist-get s :path)
                       (plist-get s :projectName) (plist-get s :projectType))))
      (when classpath
        (princ "\nRuntime classpath of this file's project:\n")
        (seq-doseq (c (plist-get classpath :classpaths))
          (princ (format "  %s\n" c)))
        (seq-doseq (c (plist-get classpath :modulepaths))
          (princ (format "  %s (module path)\n" c))))
      (princ "\nJDKs:\n")
      (seq-doseq (j jdks)
        (princ (format "  %s  %s\n" (plist-get j :version) (plist-get j :path))))
      (princ "\nTroubleshooting:\n")
      (cl-loop for (k v) on info by #'cddr
               do (princ (format "  %s: %s\n" (substring (symbol-name k) 1)
                                 (if (vectorp v)
                                     (mapconcat (lambda (x) (format "%s" x))
                                                v "\n    ")
                                   v)))))))

(eglot-trx-define-extension jdtls/commands
  "Build, reload the project, copy the classpath, go to super implementation."
  :servers eglot-trx-jdtls--server-names)

;;;; jdtls/format-settings

(defun eglot-trx-jdtls--format-setting (_server section path)
  "Answer the configuration SECTION for the file PATH, or return nil.
Answer java.format.tabSize and java.format.insertSpaces from the
buffer visiting PATH.  For `eglot-trx-add-configuration-handler'."
  (when-let* (((member section '("java.format.tabSize"
                                 "java.format.insertSpaces")))
              (path)
              (buffer (find-buffer-visiting path)))
    (plist-get (eglot-trx-formatting-options buffer)
               (if (equal section "java.format.tabSize")
                   :tabSize :insertSpaces))))

(eglot-trx-add-configuration-handler 'jdtls/format-settings
                                     #'eglot-trx-jdtls--format-setting)

(eglot-trx-define-extension jdtls/format-settings
  "Tell jdtls the buffer's indentation (java.format.tabSize, insertSpaces)."
  :servers eglot-trx-jdtls--server-names)

;;;; jdtls/ignores

(defconst eglot-trx-jdtls--default-import-exclusions
  '("**/node_modules/**" "**/.metadata/**" "**/archetype-resources/**"
    "**/META-INF/maven/**")
  "The value of java.import.exclusions jdtls uses when it is not set.")

(defun eglot-trx-jdtls--import-exclusions (server)
  "Return java.import.exclusions for jdtls SERVER, a vector of globs.
jdtls's defaults, and the patterns ignored by eglot-trx-ignores in its
project: those anchored in the project as absolute globs, the others
under any directory."
  (let ((root (file-name-as-directory
               (expand-file-name (project-root (eglot--project server))))))
    (vconcat
     (delete-dups
      (append eglot-trx-jdtls--default-import-exclusions
              (cl-loop for (anchored . glob)
                       in (eglot-trx-ignores-server-patterns server)
                       collect (concat (if anchored root "**/")
                                       glob
                                       (and (string-suffix-p "/" glob)
                                            "**"))))))))

(eglot-trx-define-extension jdtls/ignores
  "Exclude the ignored directories from jdtls's imports (java.import.exclusions)."
  :servers eglot-trx-jdtls--server-names
  :init-options
  (lambda (server)
    (when (eglot-trx-jdtls--server-p server)
      `(:settings
        (:java (:import (:exclusions
                         ,(eglot-trx-jdtls--import-exclusions server)))))))
  :workspace-configuration
  (lambda (server)
    `(:java (:import (:exclusions
                      ,(eglot-trx-jdtls--import-exclusions server))))))

;;;; Starting jdtls

(defcustom eglot-trx-jdtls-program "jdtls"
  "The jdtls launcher script.
`eglot-trx-jdtls-contact' passes JVM arguments with --jvm-arg, as the
launcher shipped with jdtls expects."
  :type 'string
  :group 'eglot-trx-jdtls)

(defcustom eglot-trx-jdtls-lombok 'auto
  "The Lombok jar to load into jdtls, so it understands Lombok annotations.
`auto' means the newest Lombok in the Maven or Gradle caches, if any;
nil means none.  Used by `eglot-trx-jdtls-contact'."
  :type '(choice (const :tag "Newest in the Maven or Gradle caches" auto)
                 (const :tag "None" nil)
                 (file :tag "Jar file"))
  :group 'eglot-trx-jdtls)

(defcustom eglot-trx-jdtls-jvm-args nil
  "Extra JVM arguments for jdtls, e.g. (\"-XX:+UseZGC\" \"-Xmx4G\").
Used by `eglot-trx-jdtls-contact'."
  :type '(repeat string)
  :group 'eglot-trx-jdtls)

(defcustom eglot-trx-jdtls-bundles nil
  "Jar files of jdtls plugins (\"bundles\") to load, e.g. java-debug.
Each entry is a file name, possibly with wildcards.  Missing files are
reported and skipped.  Used by `eglot-trx-jdtls-contact'."
  :type '(repeat string)
  :group 'eglot-trx-jdtls)

(defcustom eglot-trx-jdtls-initialization-options nil
  "Initialization options for jdtls, a plist.
For example
  (:settings (:java (:contentProvider (:preferred \"fernflower\"))))
eglot-trx extensions add their options to these.  Used by
`eglot-trx-jdtls-contact'."
  :type 'sexp
  :group 'eglot-trx-jdtls)

(defun eglot-trx-jdtls--version< (a b)
  "Non-nil if version string A is older than B; unparsable ones are oldest."
  (let ((va (ignore-errors (version-to-list a)))
        (vb (ignore-errors (version-to-list b))))
    (cond ((null vb) nil)
          ((null va) t)
          (t (version-list-< va vb)))))

(defun eglot-trx-jdtls--find-lombok ()
  "Return the newest Lombok jar in the Maven or Gradle caches, or nil."
  (let* ((m2 (expand-file-name "~/.m2/repository/org/projectlombok/lombok"))
         (gradle (expand-file-name
                  "caches/modules-2/files-2.1/org.projectlombok/lombok"
                  (or (getenv "GRADLE_USER_HOME") "~/.gradle")))
         (jars (cl-remove-if
                (lambda (f) (string-match-p "-\\(sources\\|javadoc\\)\\.jar\\'" f))
                (append (file-expand-wildcards
                         (expand-file-name "*/lombok-*.jar" m2))
                        (file-expand-wildcards
                         (expand-file-name "*/*/lombok-*.jar" gradle))))))
    (car (last (sort jars
                     :lessp #'eglot-trx-jdtls--version<
                     :key (lambda (f)
                            (string-remove-prefix
                             "lombok-" (file-name-base f))))))))

(defun eglot-trx-jdtls--lombok-jar ()
  "Return the Lombok jar to use, according to `eglot-trx-jdtls-lombok'."
  (pcase eglot-trx-jdtls-lombok
    ('auto (eglot-trx-jdtls--find-lombok))
    ('nil nil)
    (file (let ((file (expand-file-name file)))
            (if (file-readable-p file)
                file
              (display-warning 'eglot-trx
                               (format "Lombok jar %s not found" file))
              nil)))))

(defun eglot-trx-jdtls--bundles ()
  "Return the existing bundle jars of `eglot-trx-jdtls-bundles'."
  (cl-loop for pattern in eglot-trx-jdtls-bundles
           for files = (file-expand-wildcards (expand-file-name pattern))
           unless files
           do (display-warning 'eglot-trx
                               (format "jdtls bundle %s not found" pattern))
           append files))

;;;###autoload
(defun eglot-trx-jdtls-contact (&optional _interactive _project)
  "Return the contact to start jdtls with, for `eglot-server-programs'.
The command is `eglot-trx-jdtls-program' with JVM arguments: a Lombok
agent (see `eglot-trx-jdtls-lombok') and `eglot-trx-jdtls-jvm-args'.
The initialization options are `eglot-trx-jdtls-initialization-options'
with the jars of `eglot-trx-jdtls-bundles' that exist.  Use it as

  (add-to-list \\='eglot-server-programs
               \\='((java-mode java-ts-mode) . eglot-trx-jdtls-contact))"
  (let* ((lombok (eglot-trx-jdtls--lombok-jar))
         (bundles (eglot-trx-jdtls--bundles))
         (options (eglot-trx--merge-init-options
                   eglot-trx-jdtls-initialization-options
                   (and bundles `(:bundles ,(vconcat bundles))))))
    `(,eglot-trx-jdtls-program
      ,@(mapcar (lambda (arg) (concat "--jvm-arg=" arg))
                (append (and lombok (list (concat "-javaagent:" lombok)))
                        eglot-trx-jdtls-jvm-args))
      ,@(and options (list :initializationOptions options)))))

;;;; Keymap

(defvar-keymap eglot-trx-jdtls-command-map
  :doc "Keymap for eglot-trx's jdtls commands.
Not bound by default; e.g.
  (keymap-set eglot-trx-command-map \"J\" \\='eglot-trx-jdtls-command-map)"
  "b" #'eglot-trx-jdtls-build-workspace
  "r" #'eglot-trx-jdtls-reload-project
  "c" #'eglot-trx-jdtls-copy-classpath
  "s" #'eglot-trx-jdtls-super-implementation
  "i" #'eglot-trx-jdtls-project-info)
(fset 'eglot-trx-jdtls-command-map eglot-trx-jdtls-command-map)

(provide 'eglot-trx-jdtls)
;;; eglot-trx-jdtls.el ends here
