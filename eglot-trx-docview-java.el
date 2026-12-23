;;; eglot-trx-docview-java.el --- Javadoc for the documentation view  -*- lexical-binding: t; -*-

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

;; Java support for the documentation view.
;;
;; With jdtls, the subject of the documentation view gets :javadoc, a
;; plist describing the documented item: package, class, member and
;; parameter types (from the hover's signature), and where its
;; documentation may be (from the definition's jdt:// URI: the jar,
;; Maven coordinates and the javadoc location jdtls computed, which for
;; the JDK is docs.oracle.com and for Maven jars the -javadoc.jar next
;; to the jar).  It also gets names such as "String.toUpperCase" for
;; the `devdocs' source (DevDocs' "openjdk" documents).
;;
;; The `javadoc' source shows the item's Javadoc page, narrowed to the
;; member.  It reads, in order (jars with unzip, asynchronously, and
;; keeping the latest results):
;;
;; - local JDK documentation (`eglot-trx-docview-java-jdk-docs');
;; - the -javadoc.jar of the dependency, in ~/.m2, the Gradle cache or
;;   `eglot-trx-docview-java-javadoc-directory';
;; - for the project's own classes, the output of "mvn javadoc:javadoc"
;;   or "gradle javadoc" (`eglot-trx-docview-java-project-docs');
;; - the web: docs.oracle.com for the JDK, javadoc.io for Maven
;;   artifacts (`eglot-trx-docview-java-web-url').
;;
;; `eglot-trx-docview-java-download-javadoc' gets -javadoc.jar files,
;; for the dependency at point or, with Maven, for all of them, so that
;; the documentation is available offline.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'dom)
(require 'format-spec)
(require 'project)
(require 'url-util)
(require 'eglot)
(require 'eglot-trx)
(require 'eglot-trx-docview)

(declare-function compilation-start "compile")

(defcustom eglot-trx-docview-java-jdk-docs nil
  "Directories holding local JDK API documentation, tried in order.
Each is the \"api\" directory of the JDK documentation (containing
\"java.base/java/lang/String.html\", or \"java/lang/String.html\" for
JDK 8), such as an unpacked JDK documentation archive or
\"/usr/share/javadoc/java-21-openjdk/api\"."
  :type '(repeat directory)
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-java-project-docs
  '("target/reports/apidocs" "target/site/apidocs" "build/docs/javadoc")
  "Where builds put the Javadoc of a project, relative to its root.
Tried for classes of the project, in the directory of the nearest
build file (pom.xml, build.gradle) and in the project root."
  :type '(repeat string)
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-java-javadoc-directory
  (locate-user-emacs-file "eglot-trx/javadoc/")
  "Where `eglot-trx-docview-java-download-javadoc' puts -javadoc.jar files.
Used when Maven is not available; jars are in GROUP/ subdirectories.
The `javadoc' source also looks here."
  :type 'directory
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-java-web-url "https://javadoc.io/static/%g/%a/%v/"
  "Where the Javadoc of Maven artifacts is on the web, or nil for nowhere.
%g, %a and %v are replaced by the group, artifact and version; the
page path, such as \"org/example/Thing.html\", is appended."
  :type '(choice (const :tag "Nowhere" nil) string)
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-java-repository-url "https://repo1.maven.org/maven2/"
  "Maven repository from which -javadoc.jar files are downloaded.
Used by `eglot-trx-docview-java-download-javadoc' without Maven."
  :type 'string
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-java-unzip-program "unzip"
  "Program that extracts pages from -javadoc.jar files, like unzip."
  :type 'string
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-java-maven-program "mvn"
  "The Maven program, used to download -javadoc.jar files."
  :type 'string
  :group 'eglot-trx-docview)

;;;; jdt:// URIs

(defun eglot-trx-docview-java--memento-split (s)
  "Return the pieces of S separated by \"=/\" not escaped by a backslash.
The pieces are not unescaped."
  (let ((i 0) (start 0) (n (length s)) pieces)
    (while (< i n)
      (let ((c (aref s i)))
        (cond ((eq c ?\\) (cl-incf i 2))
              ((and (eq c ?=) (< (1+ i) n) (eq (aref s (1+ i)) ?/))
               (push (substring s start i) pieces)
               (setq i (+ i 2) start i))
              (t (cl-incf i)))))
    (push (substring s start) pieces)
    (nreverse pieces)))

(defun eglot-trx-docview-java--unescape (s)
  "Return S with backslash escapes removed."
  (replace-regexp-in-string "\\\\\\(.\\)" "\\1" s t))

(defun eglot-trx-docview-java--coordinates-from-path (jar)
  "Return (GROUP ARTIFACT VERSION) of the JAR file, from its path, or nil.
JAR must be in a Maven repository or the Gradle cache."
  (cond
   ((null jar) nil)
   ((string-match "/files-2\\.1/\\([^/]+\\)/\\([^/]+\\)/\\([^/]+\\)/[^/]+/[^/]+\\.jar\\'"
                  jar)
    (list (match-string 1 jar) (match-string 2 jar) (match-string 3 jar)))
   ((string-match "/repository/\\(.+\\)/\\([^/]+\\)/\\([^/]+\\)/\\([^/]+\\)\\.jar\\'"
                  jar)
    (let ((group (match-string 1 jar))
          (artifact (match-string 2 jar))
          (version (match-string 3 jar))
          (base (match-string 4 jar)))
      (when (string-prefix-p (concat artifact "-" version) base)
        (list (string-replace "/" "." group) artifact version))))))

(defun eglot-trx-docview-java-parse-uri (uri)
  "Return what the jdt:// URI of a class file designates, as a plist.
The plist has :package, :class (the top-level class), :module (for
JDK classes), :jar, :javadoc-location and the Maven coordinates
:group, :artifact and :version, when known.  Return nil if URI is
not a jdt://contents URI."
  (when (and uri (string-match
                  (concat "\\`jdt://contents/\\([^/?]+\\)/\\([^/?]*\\)/"
                          "\\([^/?]+\\)\\.\\(?:java\\|class\\)\\(?:\\?\\(.*\\)\\)?\\'")
                  uri))
    (let* ((container (url-unhex-string (match-string 1 uri)))
           (package (url-unhex-string (match-string 2 uri)))
           (class (url-unhex-string (match-string 3 uri)))
           (query (and (match-string 4 uri)
                       (decode-coding-string
                        (url-unhex-string (match-string 4 uri)) 'utf-8)))
           (query (and query (string-remove-prefix "=" query)))
           (pieces (and query (eglot-trx-docview-java--memento-split query)))
           (root (car pieces))
           (jar (when-let* ((i (and root (string-search "/" root))))
                  (let ((path (eglot-trx-docview-java--unescape
                               (substring root (1+ i)))))
                    (substring path 0 (string-search "`" path)))))
           (attributes (cl-loop for (key value) on (mapcar
                                                    #'eglot-trx-docview-java--unescape
                                                    (cdr pieces))
                                when (and key (not (string-empty-p key)))
                                collect (cons key value)))
           (attribute (lambda (key) (cdr (assoc key attributes))))
           (coordinates (if (funcall attribute "maven.groupId")
                            (list (funcall attribute "maven.groupId")
                                  (funcall attribute "maven.artifactId")
                                  (funcall attribute "maven.version"))
                          (eglot-trx-docview-java--coordinates-from-path jar))))
      (list :package (if (string-match-p "\\`(default package)\\'" package)
                         ""
                       package)
            :class class
            :module (and (not (string-match-p "\\.\\(?:jar\\|zip\\)\\'" container))
                         container)
            :jar (and jar (not (string-empty-p jar)) jar)
            :javadoc-location (funcall attribute "javadoc_location")
            :group (nth 0 coordinates)
            :artifact (nth 1 coordinates)
            :version (nth 2 coordinates)))))

(defun eglot-trx-docview-java--file-package (file)
  "Return the package declared in the Java source FILE, or \"\"."
  (let ((buffer (find-buffer-visiting file)))
    (with-temp-buffer
      (if buffer
          (insert-buffer-substring buffer)
        (ignore-errors (insert-file-contents file nil 0 16384)))
      (goto-char (point-min))
      (if (re-search-forward
           "^[ \t]*package[ \t\n]+\\([[:alnum:]_$.]+\\)[ \t\n]*;" nil t)
          (match-string-no-properties 1)
        ""))))

;;;; Signatures

(defun eglot-trx-docview-java--strip-generics (s)
  "Return S without type arguments, such as \"<String>\"."
  (let ((prev nil))
    (while (not (equal prev s))
      (setq prev s
            s (replace-regexp-in-string "<[^<>]*>" "" s t t)))
    s))

(defun eglot-trx-docview-java--simple-type (type)
  "Return the simple name of TYPE, a parameter type, normalized.
\"java.util.Map.Entry<K, V>\" gives \"Entry\", \"java.lang.String...\"
and \"String[]\" both give \"String[]\", JDK 8's \"char:A\" gives
\"char[]\"."
  (let* ((type (string-trim (eglot-trx-docview-java--strip-generics type)))
         (type (replace-regexp-in-string ":A" "[]" type t t))
         (type (replace-regexp-in-string "\\.\\.\\.\\'" "[]" type t t))
         (dims (and (string-match "\\(\\(?:\\[\\]\\)*\\)\\'" type)
                    (match-string 1 type)))
         (base (substring type 0 (- (length type) (length dims)))))
    (concat (if (string-match "[.$]\\([^.$]+\\)\\'" base)
                (match-string 1 base)
              base)
            dims)))

(defun eglot-trx-docview-java--split-params (s)
  "Return the parameters of the list S, split at commas outside <>."
  (let ((depth 0) (start 0) params)
    (dotimes (i (length s))
      (pcase (aref s i)
        (?< (cl-incf depth))
        (?> (cl-decf depth))
        (?, (when (zerop depth)
              (push (substring s start i) params)
              (setq start (1+ i))))))
    (push (substring s start) params)
    (cl-remove-if #'string-empty-p (mapcar #'string-trim (nreverse params)))))

(defun eglot-trx-docview-java--param-type (param)
  "Return the simple type of the declared parameter PARAM.
PARAM is like \"final Map<String, X> m\"."
  (let ((words (cl-remove-if
                (lambda (w) (or (string-prefix-p "@" w) (equal w "final")))
                (split-string (eglot-trx-docview-java--strip-generics param)))))
    (eglot-trx-docview-java--simple-type
     (if (cdr words) (car (last words 2)) (car words)))))

(defun eglot-trx-docview-java-parse-signature (signature package)
  "Return what the hover SIGNATURE of jdtls declares, as a plist.
PACKAGE is the package of the declaring class.  The plist has :kind
\(`type', `method' or `field'), :class (\"Outer.Inner\", or nil if the
signature does not tell, as for fields), :member (nil for types,
\"<init>\" for constructors) and :params (simple parameter types)."
  (let ((signature (string-trim (or signature ""))))
    (if-let* ((open (string-search "(" signature)))
        ;; A method: "<T> List<T> java.util.List.of(T e)".
        (let* ((head (eglot-trx-docview-java--strip-generics
                      (substring signature 0 open)))
               (qualified (car (last (split-string head))))
               (close (let ((depth 0) (i open) end)
                        (while (and (not end) (< i (length signature)))
                          (pcase (aref signature i)
                            (?\( (cl-incf depth))
                            (?\) (when (zerop (cl-decf depth)) (setq end i))))
                          (cl-incf i))
                        (or end (length signature))))
               (params (mapcar #'eglot-trx-docview-java--param-type
                               (eglot-trx-docview-java--split-params
                                (substring signature (1+ open) close))))
               (prefix (if (string-empty-p package) "" (concat package "."))))
          (when (and qualified (string-prefix-p prefix qualified)
                     (string-match "\\`\\(.+\\)\\.\\([^.]+\\)\\'"
                                   (substring qualified (length prefix))))
            (let ((class (match-string 1 (substring qualified (length prefix))))
                  (name (match-string 2 (substring qualified (length prefix)))))
              (list :kind 'method
                    :class class
                    :member (if (equal name (car (last (split-string class "\\."))))
                                "<init>"
                              name)
                    :params params))))
      (let ((words (split-string (eglot-trx-docview-java--strip-generics
                                  signature))))
        (cond
         ((null words) nil)
         ;; A type: "java.util.List<String>".
         ((null (cdr words))
          (let ((qualified (car words))
                (prefix (if (string-empty-p package) "" (concat package "."))))
            (when (and (string-prefix-p prefix qualified)
                       (> (length qualified) (length prefix)))
              (list :kind 'type :class (substring qualified (length prefix))))))
         ;; A field or variable: "Locale ROOT".
         (t (list :kind 'field :member (car (last words)))))))))

(defun eglot-trx-docview-java--hover-signature (hover)
  "Return the Java signature at the top of HOVER, or nil."
  (let ((contents (plist-get hover :contents)))
    (cond
     ((vectorp contents)
      (cl-loop for c across contents
               when (and (listp c) (equal (plist-get c :language) "java"))
               return (plist-get c :value)))
     ((and (listp contents) (plist-get contents :language))
      (plist-get contents :value))
     ((and (listp contents) (stringp (plist-get contents :value))
           (string-match "```java\n\\(\\(?:.\\|\n\\)*?\\)\n```"
                         (plist-get contents :value)))
      (match-string 1 (plist-get contents :value))))))

(defun eglot-trx-docview-java-describe (definitions hover)
  "Return the :javadoc plist of a subject, or nil.
DEFINITIONS are the Locations of the definition, HOVER the hover.
The plist has the keys of `eglot-trx-docview-java-parse-uri' (or
:file, for a definition in a source file), with :class narrowed to
the nested class if any, and :member and :params of
`eglot-trx-docview-java-parse-signature'."
  (when-let* ((location (car definitions))
              (uri (plist-get location :uri))
              (where (or (eglot-trx-docview-java-parse-uri uri)
                         (and (string-prefix-p "file:" uri)
                              (string-suffix-p ".java" uri)
                              (let ((file (eglot-uri-to-path uri)))
                                (list :package (eglot-trx-docview-java--file-package
                                                file)
                                      :class (file-name-base file)
                                      :file file))))))
    (let* ((signature (eglot-trx-docview-java--hover-signature hover))
           (parsed (and signature
                        (eglot-trx-docview-java-parse-signature
                         signature (plist-get where :package)))))
      (when (or parsed (null signature))
        (let ((class (or (plist-get parsed :class) (plist-get where :class))))
          (when (and (plist-get parsed :class)
                     (not (equal (car (split-string (plist-get parsed :class) "\\."))
                                 (plist-get where :class))))
            ;; Declared in another top-level class than the definition's
            ;; file: trust the file.
            (setq class (plist-get where :class)))
          (setq where (plist-put (copy-sequence where) :class class))
          (append (list :member (plist-get parsed :member)
                        :params (plist-get parsed :params)
                        :kind (plist-get parsed :kind))
                  where))))))

(defun eglot-trx-docview-java-names (javadoc)
  "Return lookup names, most qualified first, for the JAVADOC plist."
  (let* ((class (plist-get javadoc :class))
         (package (plist-get javadoc :package))
         (member (plist-get javadoc :member))
         (member (unless (equal member "<init>") member)))
    (delete-dups
     (delq nil
           (list (and member (concat class "." member))
                 (and (not member) package (not (string-empty-p package))
                      (concat package "." class))
                 class)))))

(defun eglot-trx-docview-java--subject (subject done)
  "Add what the documentation of the Java item is to SUBJECT, call DONE."
  (when-let* ((javadoc (eglot-trx-docview-java-describe
                        (plist-get subject :definitions)
                        (plist-get subject :hover))))
    (setq subject (plist-put subject :javadoc javadoc))
    (setq subject (apply #'eglot-trx-docview-add-names subject
                         (eglot-trx-docview-java-names javadoc))))
  (funcall done subject)
  nil)

(add-hook 'eglot-trx-docview-subject-functions #'eglot-trx-docview-java--subject)

;;;; Finding pages

(defun eglot-trx-docview-java-page-path (javadoc)
  "Return the path of the page of the JAVADOC plist, below the API root."
  (let ((package (plist-get javadoc :package)))
    (concat (if (string-empty-p package)
                ""
              (concat (string-replace "." "/" package) "/"))
            (plist-get javadoc :class) ".html")))

(defun eglot-trx-docview-java--web-location-p (location)
  "Return non-nil if the javadoc LOCATION is on the web."
  (and location (string-match-p "\\`https?://" location)))

(defun eglot-trx-docview-java-web-url (javadoc)
  "Return the web URL of the page of the JAVADOC plist, or nil."
  (let ((location (plist-get javadoc :javadoc-location))
        (path (eglot-trx-docview-java-page-path javadoc)))
    (cond
     ((eglot-trx-docview-java--web-location-p location)
      (concat (file-name-as-directory location)
              (when-let* ((module (plist-get javadoc :module)))
                (concat module "/"))
              path))
     ((and eglot-trx-docview-java-web-url (plist-get javadoc :group)
           (plist-get javadoc :artifact) (plist-get javadoc :version))
      (concat (format-spec eglot-trx-docview-java-web-url
                           `((?g . ,(plist-get javadoc :group))
                             (?a . ,(plist-get javadoc :artifact))
                             (?v . ,(plist-get javadoc :version))))
              path)))))

(defun eglot-trx-docview-java--javadoc-jars (javadoc)
  "Return the -javadoc.jar files that may document JAVADOC, existing first.
Only existing files are returned."
  (let* ((location (plist-get javadoc :javadoc-location))
         (group (plist-get javadoc :group))
         (artifact (plist-get javadoc :artifact))
         (version (plist-get javadoc :version))
         (name (and artifact version (format "%s-%s-javadoc.jar" artifact version)))
         (jar (plist-get javadoc :jar)))
    (cl-remove-if-not
     #'file-regular-p
     (delete-dups
      (delq nil
            (append
             (list (and location
                        (string-match "\\`jar:\\(file:.*?\\)!/" location)
                        (eglot-uri-to-path (match-string 1 location)))
                   (and jar (string-match "\\`\\(.*\\)\\.jar\\'" jar)
                        (concat (match-string 1 jar) "-javadoc.jar"))
                   (and name group
                        (expand-file-name
                         (concat group "/" name)
                         eglot-trx-docview-java-javadoc-directory))
                   (and name group
                        (expand-file-name
                         (format "~/.m2/repository/%s/%s/%s/%s"
                                 (string-replace "." "/" group)
                                 artifact version name))))
             (and name group
                  (file-expand-wildcards
                   (expand-file-name
                    (format "~/.gradle/caches/modules-2/files-2.1/%s/%s/%s/*/%s"
                            group artifact version name))))))))))

(defun eglot-trx-docview-java--project-roots (javadoc)
  "Return the directories where the project of JAVADOC's file builds."
  (when-let* ((file (plist-get javadoc :file)))
    (delete-dups
     (delq nil
           (list (cl-some (lambda (build)
                            (locate-dominating-file file build))
                          '("pom.xml" "build.gradle" "build.gradle.kts"))
                 (when-let* ((project (let ((default-directory
                                             (file-name-directory file)))
                                        (project-current))))
                   (project-root project)))))))

(defun eglot-trx-docview-java-local-pages (javadoc)
  "Return the local places of the page of the JAVADOC plist, best first.
Each is (DESCRIPTION . PLACE), PLACE being (file FILE) or (jar JAR
ENTRY); jar entries are not checked."
  (let* ((path (eglot-trx-docview-java-page-path javadoc))
         (module (plist-get javadoc :module))
         (location (plist-get javadoc :javadoc-location))
         ;; JDK classes are in modules, or rt.jar before JDK 9.
         (jdk (and (not (plist-get javadoc :group))
                   (or module
                       (string-suffix-p "/rt.jar" (or (plist-get javadoc :jar) "")))))
         (files nil))
    (cl-flet ((add (description file)
                (when (file-regular-p file)
                  (push (cons description (list 'file file)) files))))
      (when jdk
        (dolist (dir eglot-trx-docview-java-jdk-docs)
          (add "local JDK documentation"
               (expand-file-name (concat module "/" path) dir))
          (add "local JDK documentation" (expand-file-name path dir))))
      (when (and location (string-prefix-p "file:" location))
        (add "local documentation"
             (expand-file-name (concat (and module (concat module "/")) path)
                               (eglot-uri-to-path location)))
        (add "local documentation"
             (expand-file-name path (eglot-uri-to-path location))))
      (dolist (root (eglot-trx-docview-java--project-roots javadoc))
        (dolist (dir eglot-trx-docview-java-project-docs)
          (add "project documentation"
               (expand-file-name path (expand-file-name dir root))))))
    (append (nreverse files)
            (mapcar (lambda (jar)
                      (cons (file-name-nondirectory jar) (list 'jar jar path)))
                    (eglot-trx-docview-java--javadoc-jars javadoc)))))

(defun eglot-trx-docview-java--jar-entry (jar entry done)
  "Extract ENTRY of the JAR file asynchronously, then call DONE.
DONE gets the contents of the entry, a string, or nil if the jar does
not have it.  Entries below a module directory, \"MODULE/ENTRY\", are
found too.  Return a function that cancels the extraction; DONE is
never called before this returns."
  (let ((proc nil) (cancelled nil))
    (cl-labels
        ((run (patterns)
           (if (null patterns)
               (funcall done nil)
             (let ((buffer (generate-new-buffer " *eglot-trx unzip*" t))
                   (errors (generate-new-buffer " *eglot-trx unzip errors*" t)))
               (with-current-buffer buffer (set-buffer-multibyte nil))
               (setq proc
                     (make-process
                      :name "eglot-trx-unzip"
                      :buffer buffer
                      :command (list eglot-trx-docview-java-unzip-program
                                     "-p" jar (car patterns))
                      :coding 'binary
                      :connection-type 'pipe
                      :noquery t
                      :stderr errors
                      :sentinel
                      (lambda (p _event)
                        (unless (process-live-p p)
                          (let ((html
                                 (and (not cancelled)
                                      (eql 0 (process-exit-status p))
                                      (buffer-live-p buffer)
                                      (with-current-buffer buffer
                                        (when (> (buffer-size) 0)
                                          (decode-coding-region
                                           (point-min) (point-max) 'utf-8)
                                          (set-buffer-multibyte t)
                                          (buffer-string))))))
                            (eglot-trx-docview-java--kill-process-buffers
                             buffer errors)
                            (unless cancelled
                              (if html
                                  (funcall done html)
                                (run (cdr patterns)))))))))))))
      (run (list entry (concat "*/" entry)))
      (lambda ()
        (setq cancelled t)
        (when (process-live-p proc)
          (delete-process proc))))))

(defun eglot-trx-docview-java--kill-process-buffers (&rest buffers)
  "Kill BUFFERS, and the processes of those that have one."
  (dolist (buffer buffers)
    (when (buffer-live-p buffer)
      (when-let* ((p (get-buffer-process buffer)))
        (delete-process p))
      (kill-buffer buffer))))

(defun eglot-trx-docview-java--read-place (place done)
  "Read the HTML at the local PLACE, then call DONE with it, or nil.
A file is read at once, calling DONE before returning nil; a jar entry
is extracted asynchronously, and the value is a function that cancels
that."
  (pcase place
    (`(file ,file) (funcall done (with-temp-buffer
                                   (insert-file-contents file)
                                   (buffer-string)))
                   nil)
    (`(jar ,jar ,entry) (eglot-trx-docview-java--jar-entry jar entry done))))

(defconst eglot-trx-docview-java--cache-size 16
  "The number of local Javadoc lookups kept in the cache.")

(defvar eglot-trx-docview-java--cache nil
  "The latest local Javadoc lookups, most recent first.
Each element is (KEY . RESULT): KEY, from
`eglot-trx-docview-java--cache-key', and RESULT, `none' if no local
place had the page, else a list of the payload.")

(defun eglot-trx-docview-java--cache-key (javadoc places)
  "Return the cache key of the lookup of JAVADOC in the local PLACES.
That is JAVADOC and PLACES, each with the modification time of its
file or jar, so that a changed file is read again."
  (cons javadoc
        (mapcar (lambda (place)
                  (cons place (file-attribute-modification-time
                               (file-attributes (nth 2 place)))))
                places)))

(defun eglot-trx-docview-java--cache-get (key)
  "Return the cache entry (KEY . RESULT) of KEY, or nil."
  (when-let* ((hit (assoc key eglot-trx-docview-java--cache)))
    (setq eglot-trx-docview-java--cache
          (cons hit (delq hit eglot-trx-docview-java--cache)))
    hit))

(defun eglot-trx-docview-java--cache-put (key result)
  "Remember RESULT for KEY, forgetting the oldest entry beyond the size."
  (setq eglot-trx-docview-java--cache
        (take eglot-trx-docview-java--cache-size
              (cons (cons key result)
                    (cl-remove key eglot-trx-docview-java--cache
                               :key #'car :test #'equal)))))

;;;; Extracting

(defun eglot-trx-docview-java--anchor-params (id name)
  "Return the parameter types of anchor ID if it is of method NAME.
The value is (PARAMS), PARAMS being simple type names, or nil if ID is
not an anchor of NAME.  Anchors are \"name(java.lang.String,int)\"
\(JDK 9 and later) or \"name-java.lang.String-int-\" (JDK 8)."
  (cond
   ((and (string-prefix-p (concat name "(") id) (string-suffix-p ")" id))
    (list (mapcar #'eglot-trx-docview-java--simple-type
                  (eglot-trx-docview-java--split-params
                   (substring id (1+ (length name)) -1)))))
   ((and (string-prefix-p (concat name "-") id) (string-suffix-p "-" id)
         (>= (length id) (+ 2 (length name))))
    (list (mapcar #'eglot-trx-docview-java--simple-type
                  (split-string (substring id (1+ (length name)) -1) "-" t))))))

(defun eglot-trx-docview-java--anchors (dom)
  "Return the anchor names of DOM: ids, and names of `a' elements."
  (let (ids)
    (dom-search dom (lambda (n)
                      (when-let* ((id (or (dom-attr n 'id)
                                          (and (eq (dom-tag n) 'a)
                                               (dom-attr n 'name)))))
                        (push id ids))
                      nil))
    (nreverse ids)))

(defun eglot-trx-docview-java-member-anchor (dom javadoc)
  "Return the anchor in DOM documenting the member of JAVADOC, or nil.
Overloads are told apart by the simple types of the parameters, then
by their number."
  (let* ((member (plist-get javadoc :member))
         (anchors (eglot-trx-docview-java--anchors dom))
         (names (if (equal member "<init>")
                    (list "<init>"
                          (car (last (split-string (plist-get javadoc :class)
                                                   "\\."))))
                  (list member))))
    (if (not (eq (plist-get javadoc :kind) 'method))
        (car (member member anchors))
      (let* ((params (plist-get javadoc :params))
             (candidates
              (cl-loop for id in anchors
                       for found = (cl-some (lambda (name)
                                              (eglot-trx-docview-java--anchor-params
                                               id name))
                                            names)
                       when found collect (cons id (car found)))))
        (car (or (cl-find params candidates :key #'cdr :test #'equal)
                 (cl-find (length params) candidates
                          :key (lambda (c) (length (cdr c))))
                 (car candidates)))))))

(defun eglot-trx-docview-java-member-block (dom id)
  "Return the part of Javadoc DOM documenting the anchor ID, or nil.
In JDK 16 and later pages, that is the element with the ID; earlier,
the element following the empty `a' with that ID or name."
  (when-let* ((node (car (dom-search
                          dom (lambda (n)
                                (or (equal (dom-attr n 'id) id)
                                    (and (eq (dom-tag n) 'a)
                                         (equal (dom-attr n 'name) id))))))))
    (if (and (eq (dom-tag node) 'a) (not (dom-attr node 'href)))
        (cl-find-if #'consp (cdr (memq node (dom-children (dom-parent dom node)))))
      node)))

(defun eglot-trx-docview-java-page-top (dom)
  "Return the title and description of the class of Javadoc DOM, or nil."
  (when-let* ((description (or (car (dom-by-class dom "\\`class-description\\'"))
                               (car (dom-by-class dom "\\`description\\'")))))
    (apply #'dom-node 'div nil
           (delq nil (list (car (dom-by-class
                                 (car (dom-by-class dom "\\`header\\'"))
                                 "\\`title\\'"))
                           description)))))

(defun eglot-trx-docview-java-extract (dom javadoc)
  "Return (ANCHOR . PART), the part of page DOM documenting JAVADOC, or nil.
For a member, ANCHOR is its anchor and PART its documentation; nil if
it is not on the page.  For a class, ANCHOR is nil, PART the
description of the class."
  (if (plist-get javadoc :member)
      (when-let* ((id (eglot-trx-docview-java-member-anchor dom javadoc))
                  (part (eglot-trx-docview-java-member-block dom id)))
        (cons id part))
    (when-let* ((part (eglot-trx-docview-java-page-top dom)))
      (cons nil part))))

;;;; The `javadoc' source

(defun eglot-trx-docview-java--payload (javadoc html url where &optional key)
  "Return the payload for page HTML, documenting JAVADOC, or nil.
URL is the base for links; WHERE describes where the page is.  KEY,
if non-nil, identifies the page, whose parse is then cached (see
`eglot-trx-docview-parse-html')."
  (let ((dom (eglot-trx-docview-parse-html html key)))
    (when-let* ((found (eglot-trx-docview-java-extract dom javadoc)))
      (list :url url :anchor (car found) :where where
            :dom (eglot-trx-docview-prune (cdr found))))))

(defun eglot-trx-docview-java--describe-url (url)
  "Return a short description of where the page URL is."
  (if (string-match "\\`https?://\\([^/]+\\)" url)
      (match-string 1 url)
    url))

(defun eglot-trx-docview-java--request (subject done)
  "Find the Javadoc of SUBJECT's :javadoc, then call DONE.
The local places are tried in order, jars asynchronously; if none has
the page, the web page is fetched.  What the local places have is
cached.  Return a function that cancels the request, or nil."
  (let* ((javadoc (plist-get subject :javadoc))
         (web (and javadoc (eglot-trx-docview-java-web-url javadoc)))
         (places nil) (key nil) (hit nil)
         (cancel nil) (dead nil))
    (cl-labels
        ((finish (status payload)
           (unless dead
             (setq dead t)
             (funcall done status payload)))
         (from-web ()
           (if (not web)
               (finish 'ok nil)
             (setq cancel
                   (eglot-trx-docview-fetch
                    web
                    (lambda (status body)
                      (if (not (and (eq status 'ok) body))
                          (finish status body)
                        (condition-case err
                            (finish 'ok (eglot-trx-docview-java--payload
                                         javadoc body web
                                         (eglot-trx-docview-java--describe-url
                                          web)
                                         (eglot-trx-docview--strip-fragment
                                          web)))
                          (error (finish 'error
                                         (error-message-string err))))))))))
         (found (html where place)
           (condition-case err
               (let ((payload (eglot-trx-docview-java--payload
                               javadoc html
                               ;; Links of a jar's pages cannot be
                               ;; followed: point them at the web copy,
                               ;; if any.
                               (pcase place
                                 (`(file ,file) (concat "file://" file))
                                 (_ web))
                               where
                               ;; The page, wherever it is.
                               (cons place
                                     (and web (eglot-trx-docview--strip-fragment
                                               web))))))
                 (eglot-trx-docview-java--cache-put key (list payload))
                 (finish 'ok payload))
             (error (finish 'error (error-message-string err)))))
         (try (rest)
           (unless dead
             (condition-case err
                 (if (null rest)
                     (progn
                       (when places
                         (eglot-trx-docview-java--cache-put key 'none))
                       (from-web))
                   (pcase-let* ((`(,where . ,place) (car rest))
                                (c (eglot-trx-docview-java--read-place
                                    place
                                    (lambda (html)
                                      (if html
                                          (found html where place)
                                        (try (cdr rest)))))))
                     ;; A file is read at once, and the next place may
                     ;; have been tried already.
                     (when c (setq cancel c))))
               (error (finish 'error (error-message-string err)))))))
      (cond
       ((null javadoc) (finish 'ok nil))
       ((condition-case err
            (progn
              (setq places (eglot-trx-docview-java-local-pages javadoc)
                    key (eglot-trx-docview-java--cache-key javadoc places)
                    hit (and places (eglot-trx-docview-java--cache-get key)))
              nil)
          (error (finish 'error (error-message-string err)) t)))
       ((eq (cdr hit) 'none) (from-web))
       (hit (finish 'ok (cadr hit)))
       (t (try places)))
      (unless dead
        (lambda ()
          (setq dead t)
          (when cancel (funcall cancel)))))))

(defun eglot-trx-docview-java--render (payload)
  "Render the Javadoc PAYLOAD of `eglot-trx-docview-java--request'."
  (concat (propertize (plist-get payload :where) 'face 'eglot-trx-docview-note)
          "\n\n"
          (eglot-trx-docview-render-html (plist-get payload :dom)
                                         (plist-get payload :url))))

(eglot-trx-docview-define-source
 'javadoc
 :title "Javadoc"
 :order 20
 :delay 0.3
 :request #'eglot-trx-docview-java--request
 :key (lambda (payload)
        (list (plist-get payload :where) (plist-get payload :url)
              (plist-get payload :anchor)))
 :render #'eglot-trx-docview-java--render)

;;;; Downloading -javadoc.jar files

(defun eglot-trx-docview-java--at-point ()
  "Return the :javadoc plist of the symbol at point, asking the server."
  (let* ((server (or (eglot-current-server)
                     (user-error "No language server here")))
         (params (eglot--TextDocumentPositionParams)))
    (eglot--signal-textDocument/didChange)
    (eglot-trx-docview-java-describe
     (eglot-trx-docview--locations
      (jsonrpc-request server :textDocument/definition params))
     (jsonrpc-request server :textDocument/hover params))))

(defun eglot-trx-docview-java--maven-root ()
  "Return the root of the Maven project here, or nil."
  (let ((root (when-let* ((project (project-current))) (project-root project))))
    (if (and root (file-exists-p (expand-file-name "pom.xml" root)))
        root
      (locate-dominating-file default-directory "pom.xml"))))

(defun eglot-trx-docview-java--download (url file)
  "Download URL to FILE asynchronously."
  (make-directory (file-name-directory file) t)
  (url-retrieve
   url
   (lambda (status)
     (let ((code (bound-and-true-p url-http-response-status)))
       (if (or (plist-get status :error) (not (eql code 200)))
           (message "Could not download %s: %s" url
                    (or code (cadr (plist-get status :error))))
         (goto-char (point-min))
         (when (re-search-forward "\r?\n\r?\n" nil t)
           (let ((coding-system-for-write 'binary))
             (write-region (point) (point-max) file nil 'silent))
           (message "Downloaded %s" (abbreviate-file-name file)))))
     (kill-buffer (current-buffer)))
   nil t))

(defun eglot-trx-docview-java-download-javadoc (&optional all)
  "Download the -javadoc.jar of the dependency documenting the symbol at point.
With prefix argument ALL, download those of all the dependencies of
the Maven project.  Maven (`eglot-trx-docview-java-maven-program') is
used if available, which puts the jars in ~/.m2, using the mirrors
and credentials of its settings; otherwise the jar is downloaded from
`eglot-trx-docview-java-repository-url' into
`eglot-trx-docview-java-javadoc-directory'."
  (interactive "P")
  (let ((mvn (executable-find eglot-trx-docview-java-maven-program)))
    (if all
        (let ((default-directory (or (eglot-trx-docview-java--maven-root)
                                     (user-error "Not in a Maven project"))))
          (unless mvn (user-error "Maven not found"))
          (require 'compile)
          (compilation-start
           (format "%s dependency:resolve -Dclassifier=javadoc"
                   (shell-quote-argument mvn))
           nil (lambda (_) "*eglot-trx javadoc download*")))
      (let* ((javadoc (eglot-trx-docview-java--at-point))
             (group (plist-get javadoc :group))
             (artifact (plist-get javadoc :artifact))
             (version (plist-get javadoc :version)))
        (unless (and group artifact version)
          (user-error "No Maven artifact documents the symbol at point"))
        (cond
         (mvn
          (require 'compile)
          (compilation-start
           (format "%s dependency:get -Dtransitive=false -Dartifact=%s"
                   (shell-quote-argument mvn)
                   (let ((artifact (format "%s:%s:%s:jar:javadoc"
                                           group artifact version)))
                     (if (string-match-p "\\`[[:alnum:]._:-]+\\'" artifact)
                         artifact
                       (shell-quote-argument artifact))))
           nil (lambda (_) "*eglot-trx javadoc download*")))
         (t
          (let ((name (format "%s-%s-javadoc.jar" artifact version)))
            (eglot-trx-docview-java--download
             (format "%s%s/%s/%s/%s"
                     (file-name-as-directory eglot-trx-docview-java-repository-url)
                     (string-replace "." "/" group) artifact version name)
             (expand-file-name (concat group "/" name)
                               eglot-trx-docview-java-javadoc-directory)))))))))

(provide 'eglot-trx-docview-java)
;;; eglot-trx-docview-java.el ends here
