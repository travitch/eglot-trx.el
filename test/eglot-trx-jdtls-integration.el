;;; eglot-trx-jdtls-integration.el --- Integration tests against jdtls  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the jdtls extensions against a real jdtls in --batch, on a
;; copy of test/fixtures/java-project (a Maven project without
;; dependencies).  Tests are skipped when jdtls is not installed.
;; jdtls is looked up in $EGLOT_TRX_JDTLS, then PATH.  Each test
;; starts jdtls, which takes 10-30 seconds.
;;
;; Run with "make test-integration".

;;; Code:

(require 'ert)
(require 'eglot)
(require 'eglot-trx)
(require 'eglot-trx-jdtls)
(require 'eglot-trx-docview)

(defconst eglot-trx-jdtls-itest--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the fixture projects.")

(defun eglot-trx-jdtls-itest--wait (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun eglot-trx-jdtls-itest--visit (dir file)
  "Visit FILE of the project in DIR in `java-mode', managed by Eglot."
  (find-file (expand-file-name (concat "src/main/java/demo/" file) dir))
  (unless (derived-mode-p 'java-mode) (java-mode))
  (should (eglot-trx-jdtls-itest--wait #'eglot-managed-p 30)))

(defmacro eglot-trx-jdtls-itest--with-project (dir &rest body)
  "Run BODY with DIR bound to a copy of the fixture.
BODY runs in the Circle.java buffer, managed by jdtls, once jdtls has
started.  Afterwards shut down servers, kill buffers in the copy and
delete it."
  (declare (indent 1) (debug t))
  `(let* ((jdtls (or (getenv "EGLOT_TRX_JDTLS")
                     (executable-find "jdtls")
                     (ert-skip "jdtls not found")))
          (,dir (file-name-as-directory
                 (file-truename (make-temp-file "eglot-trx-jdtls-itest" t))))
          ;; A workspace (-data) of its own, outside the project.
          (data (make-temp-file "eglot-trx-jdtls-data" t))
          (eglot-server-programs `((java-mode ,jdtls "-data" ,data)))
          (eglot-autoshutdown nil)
          (eglot-trx-extensions nil)
          ;; The copy is not in a VCS repository: make pom.xml mark the
          ;; project root, not the directory of the first file visited.
          (project-vc-extra-root-markers '("pom.xml"))
          (auto-mode-alist (cons '("\\.java\\'" . java-mode) auto-mode-alist))
          (was-on eglot-trx-mode))
     (copy-directory (expand-file-name "java-project"
                                       eglot-trx-jdtls-itest--fixtures)
                     ,dir nil nil t)
     (eglot-trx-enable 'java-mode
                       'code-lens 'jdtls/semantic-tokens 'jdtls/class-files
                       'jdtls/code-lens 'jdtls/prompts 'jdtls/status
                       'jdtls/commands 'jdtls/format-settings)
     (unwind-protect
         (with-current-buffer (find-file-noselect
                               (expand-file-name "src/main/java/demo/Circle.java"
                                                 ,dir))
           (java-mode)
           (apply #'eglot (eglot--guess-contact))
           (should (eglot-trx-jdtls-itest--wait #'eglot-managed-p 60))
           (should (eglot-trx-jdtls-itest--wait #'eglot-trx-jdtls-ready-p 180))
           ,@body)
       (dolist (b (buffer-list))
         (when-let* ((f (buffer-file-name b)))
           (when (or (string-prefix-p ,dir (file-truename f))
                     (eglot-trx-jdtls--class-file-entry f))
             (with-current-buffer b
               (when-let* ((s (eglot-current-server)))
                 (ignore-errors (eglot-shutdown s nil 10)))
               (set-buffer-modified-p nil))
             (kill-buffer b))))
       (eglot-trx-mode (if was-on 1 -1))
       (delete-directory ,dir t)
       (delete-directory data t))))

(defun eglot-trx-jdtls-itest--goto (string)
  "Move point to the start of the first occurrence of STRING."
  (goto-char (point-min))
  (search-forward string)
  (goto-char (match-beginning 0)))

(defun eglot-trx-jdtls-itest--code-action (title)
  "Return the code action at point called TITLE."
  (let ((actions (eglot-code-actions (point) (point))))
    (or (cl-find title actions :key (lambda (a) (plist-get a :title))
                 :test #'equal)
        (ert-fail (list "No code action" title
                        (mapcar (lambda (a) (plist-get a :title)) actions))))))

(defun eglot-trx-jdtls-itest--execute (title)
  "Execute the code action at point called TITLE."
  (eglot-execute (eglot-current-server)
                 (eglot-trx-jdtls-itest--code-action title)))

(defmacro eglot-trx-jdtls-itest--choosing (&rest body)
  "Run BODY, choosing everything or the default in every prompt."
  (declare (indent 0) (debug t))
  `(cl-letf (((symbol-function 'completing-read-multiple)
              (lambda (&rest _) '("*")))
             ((symbol-function 'completing-read)
              (lambda (_prompt coll &optional _p _r _i _h def &rest _)
                (or def (car coll))))
             ((symbol-function 'read-string)
              (lambda (_prompt &optional _i _h def &rest _) def))
             ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
     ,@body))

;;;; Tests

(ert-deftest eglot-trx-jdtls-itest-activation ()
  (eglot-trx-jdtls-itest--with-project _dir
    (should (equal (sort (copy-sequence eglot-trx--active))
                   '(code-lens jdtls/class-files jdtls/code-lens
                     jdtls/commands jdtls/format-settings jdtls/prompts
                     jdtls/semantic-tokens jdtls/status)))
    (let ((opts (eglot-initialization-options (eglot-current-server))))
      (should (eq t (plist-get (plist-get opts :extendedClientCapabilities)
                               :classFileContentsSupport)))
      (should (eq t (plist-get (plist-get opts :extendedClientCapabilities)
                               :hashCodeEqualsPromptSupport))))
    (should (memq 'eglot-trx-jdtls-mode-line eglot-mode-line-format))
    (should (equal (eglot-trx-jdtls--status-string
                    (gethash (eglot-current-server) eglot-trx-jdtls--status))
                   ""))))

(ert-deftest eglot-trx-jdtls-itest-semantic-tokens ()
  (eglot-trx-jdtls-itest--with-project dir
    (eglot-trx-jdtls-itest--visit dir "Point.java")
    (should eglot-semantic-tokens-mode)
    (eglot-trx-jdtls-itest--goto "Point(")
    (let ((pos (point)))
      (should (eglot-trx-jdtls-itest--wait
               (lambda ()
                 (font-lock-ensure)
                 (memq 'eglot-semantic-record
                       (ensure-list (get-text-property pos 'face))))
               30)))))

(ert-deftest eglot-trx-jdtls-itest-class-files ()
  "Go to a JDK class, then on from there."
  (eglot-trx-jdtls-itest--with-project _dir
    (let ((server (eglot-current-server))
          (xref-prompt-for-identifier nil))
      (eglot-trx-jdtls-itest--goto "String name")
      (call-interactively #'xref-find-definitions)
      (should (equal (buffer-name) "String.java"))
      (should (eglot-trx-jdtls--class-file-entry buffer-file-name))
      (should buffer-read-only)
      (should (string-match-p "public final class String" (buffer-string)))
      (should (eglot-trx-jdtls-itest--wait #'eglot-managed-p 10))
      (should (eq (eglot-current-server) server))
      (should (string-prefix-p "jdt://"
                               (plist-get (eglot--TextDocumentIdentifier) :uri)))
      ;; jdtls answers about the class file.
      (re-search-forward "\\_<CharSequence\\_>")
      (goto-char (match-beginning 0))
      (call-interactively #'xref-find-definitions)
      (should (equal (buffer-name) "CharSequence.java"))
      (should (string-match-p "public interface CharSequence" (buffer-string)))
      (should (eglot-trx-jdtls-itest--wait #'eglot-managed-p 10))
      (revert-buffer nil t)
      (should (string-match-p "public interface CharSequence" (buffer-string))))))

(ert-deftest eglot-trx-jdtls-itest-code-lens ()
  (eglot-trx-jdtls-itest--with-project _dir
    (cl-flet ((titles (string)
                (eglot-trx-jdtls-itest--goto string)
                (mapcar (lambda (l) (plist-get (plist-get l :command) :title))
                        (eglot-trx-code-lens--on-line))))
      ;; Main calls the constructor; nothing calls describe().
      (should (eglot-trx-jdtls-itest--wait
               (lambda () (member "1 reference" (titles "public Circle(")))
               60))
      (should (member "0 references" (titles "public String describe")))
      ;; java.show.references: one reference, so go there.
      (save-window-excursion
        (eglot-trx-jdtls-itest--goto "public Circle(")
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_ coll &rest _)
                     (cl-find-if (lambda (c) (string-search "reference" c))
                                 (mapcar #'car coll)))))
          (eglot-trx-code-lens-execute))
        (should (equal (file-name-nondirectory buffer-file-name) "Main.java"))
        (should (looking-at-p "\\(new \\)?Circle(2.0)")))
      ;; No references: nothing to show.
      (eglot-trx-jdtls-itest--goto "public String describe")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ coll &rest _)
                   (cl-find-if (lambda (c) (string-search "reference" c))
                                 (mapcar #'car coll)))))
        (should-error (eglot-trx-code-lens-execute) :type 'user-error)))))

(ert-deftest eglot-trx-jdtls-itest-generate ()
  "The prompting code actions generate code."
  (eglot-trx-jdtls-itest--with-project _dir
    (eglot-trx-jdtls-itest--goto "Circle extends")
    (let ((titles (mapcar (lambda (a) (plist-get a :title))
                          (eglot-code-actions (point) (point)))))
      (dolist (title '("Generate toString()..." "Generate hashCode() and equals()..."
                       "Generate Constructors..." "Generate Getters and Setters..."
                       "Override/Implement Methods..." "Extract interface..."))
        (should (member title titles))))
    (eglot-trx-jdtls-itest--choosing
      (eglot-trx-jdtls-itest--execute "Generate toString()...")
      (should (string-search "public String toString()" (buffer-string)))
      (eglot-trx-jdtls-itest--goto "Circle extends")
      (eglot-trx-jdtls-itest--execute "Generate hashCode() and equals()...")
      (should (string-search "public int hashCode()" (buffer-string)))
      (should (string-search "public boolean equals(Object" (buffer-string)))
      (eglot-trx-jdtls-itest--goto "Circle extends")
      (eglot-trx-jdtls-itest--execute "Generate Getters and Setters...")
      (should (string-search "public double getRadius()" (buffer-string)))
      (should (string-search "public void setName(String name)" (buffer-string))))))

(ert-deftest eglot-trx-jdtls-itest-format-settings ()
  "jdtls asks for the buffer's indentation, and indents generated code so."
  (eglot-trx-jdtls-itest--with-project _dir
    (setq-local c-basic-offset 3 indent-tabs-mode nil)
    (let ((orig (symbol-function 'eglot-trx-jdtls--format-setting))
          answers)
      (cl-letf (((symbol-function 'eglot-trx-jdtls--format-setting)
                 (lambda (&rest args)
                   (let ((v (apply orig args)))
                     (push (cons (nth 1 args) v) answers)
                     v))))
        (eglot-trx-jdtls-itest--choosing
          (eglot-trx-jdtls-itest--goto "Circle extends")
          (eglot-trx-jdtls-itest--execute "Generate toString()...")))
      ;; jdtls asked through the shared workspace/configuration
      ;; handler, and got the buffer's settings.
      (should (member '("java.format.tabSize" . 3) answers))
      (should (member '("java.format.insertSpaces" . t) answers))
      (should (string-search "public String toString()" (buffer-string))))))

(ert-deftest eglot-trx-jdtls-itest-extract-interface ()
  (eglot-trx-jdtls-itest--with-project dir
    (eglot-trx-jdtls-itest--goto "Circle extends")
    (eglot-trx-jdtls-itest--choosing
      (save-window-excursion
        (eglot-trx-jdtls-itest--execute "Extract interface...")
        (should (equal (file-name-nondirectory buffer-file-name)
                       "ICircle.java"))
        (should (string-search "interface ICircle" (buffer-string)))))
    (should (file-exists-p (expand-file-name "src/main/java/demo/ICircle.java"
                                             dir)))
    (should (string-search "implements Shape, ICircle" (buffer-string)))))

(ert-deftest eglot-trx-jdtls-itest-extract-variable ()
  "Extracting goes through java/getRefactorEdit, then renames the result."
  (eglot-trx-jdtls-itest--with-project _dir
    (eglot-trx-jdtls-itest--goto "Math.PI * radius * radius")
    (let* ((beg (point))
           (end (+ beg (length "Math.PI * radius * radius")))
           (action (cl-find-if
                    (lambda (a) (string-prefix-p "Extract to local variable"
                                                 (plist-get a :title)))
                    (eglot-code-actions beg end)))
           renamed)
      (should action)
      (should (equal (plist-get (plist-get action :command) :command)
                     "java.action.applyRefactoringCommand"))
      (cl-letf (((symbol-function 'read-from-minibuffer)
                 (lambda (_prompt &rest _) (setq renamed t) "areaValue")))
        (eglot-execute (eglot-current-server) action))
      (should (string-match-p
               (if renamed
                   "double areaValue = Math.PI \\* radius \\* radius;"
                 "double \\w+ = Math.PI \\* radius \\* radius;")
               (buffer-string))))))

(ert-deftest eglot-trx-jdtls-itest-choose-imports ()
  "Organizing imports asks which List is meant."
  (eglot-trx-jdtls-itest--with-project dir
    (eglot-trx-jdtls-itest--visit dir "Ambiguous.java")
    (eglot-trx-jdtls-itest--goto "List<")
    (let (offered)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ coll &rest _)
                   (setq offered coll)
                   "java.util.List")))
        (eglot-trx-jdtls-itest--execute "Organize imports"))
      (should (member "java.awt.List" offered))
      (should (string-search "import java.util.List;" (buffer-string))))))

(ert-deftest eglot-trx-jdtls-itest-commands ()
  (eglot-trx-jdtls-itest--with-project dir
    ;; Super implementation of an overriding method.
    (save-window-excursion
      (eglot-trx-jdtls-itest--goto "describe()")
      (eglot-trx-jdtls-super-implementation)
      (should (equal (file-name-nondirectory buffer-file-name) "Base.java"))
      (should (looking-at-p "describe")))
    ;; The classpath has the project's output directory.
    (let ((kill-ring nil))
      (eglot-trx-jdtls-copy-classpath)
      (should (string-search (expand-file-name "target/classes" dir)
                             (car kill-ring))))
    (eglot-trx-jdtls-project-info)
    (with-current-buffer "*jdtls project info*"
      (should (string-search (expand-file-name "src/main/java" dir)
                             (buffer-string))))
    ;; Reloading and building do not fail.
    (eglot-trx-jdtls-reload-project)
    (let (done)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (let ((m (apply #'format-message fmt args)))
                     (when (string-prefix-p "jdtls: build " m) (setq done m))))))
        (eglot-trx-jdtls-build-workspace)
        (should (eglot-trx-jdtls-itest--wait
                 (lambda () (and done (not (equal done "jdtls: building..."))))
                 120)))
      (should (member done '("jdtls: build succeeded"
                             "jdtls: build finished with errors"))))))

;;;; Documentation view

(defun eglot-trx-jdtls-itest--javadoc-page (file class sections)
  "Write a javadoc page of CLASS to FILE, documenting SECTIONS.
SECTIONS are (ID . TEXT)."
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (insert (format "<html><body><div class=\"header\"><h1 class=\"title\">Class %s</h1></div>
<section class=\"class-description\"><div class=\"block\">About %s.</div></section>
<ul class=\"member-list\">" class class))
    (dolist (s sections)
      (insert (format "<li><section class=\"detail\" id=\"%s\"><h3>m</h3><div class=\"block\">%s</div></section></li>\n"
                      (car s) (cdr s))))
    (insert "</ul></body></html>")))

(defun eglot-trx-jdtls-itest--docview-text ()
  "Return the text of the following documentation view, or \"\"."
  (if-let* ((buffer (get-buffer "*eglot-trx-docs*")))
      (with-current-buffer buffer
        (buffer-substring-no-properties (point-min) (point-max)))
    ""))

(ert-deftest eglot-trx-jdtls-itest-javadoc ()
  "The `javadoc' section shows JDK and project documentation, offline."
  (eglot-trx-jdtls-itest--with-project dir
    (let* ((jdk (expand-file-name "jdk-docs" dir))
           (eglot-trx-docview-java-jdk-docs (list jdk))
           (eglot-trx-docview-network nil)
           (eglot-trx-docview-display 'side-window)
           (eglot-trx-docview-sources-alist '((java-mode lsp-hover javadoc))))
      (eglot-trx-jdtls-itest--javadoc-page
       (expand-file-name "java.base/java/lang/String.html" jdk) "String"
       '(("toUpperCase(java.util.Locale)" . "Upper, by locale.")
         ("toUpperCase()" . "Upper, by default.")))
      (eglot-trx-jdtls-itest--javadoc-page
       (expand-file-name "target/reports/apidocs/demo/Shape.html" dir) "Shape"
       '(("area()" . "The area of the shape.")))
      (unwind-protect
          (progn
            ;; A JDK method, from the local JDK documentation.
            (eglot-trx-jdtls-itest--goto "toUpperCase")
            (eglot-trx-docview-display)
            (should (eglot-trx-jdtls-itest--wait
                     (lambda () (string-search "Upper, by default."
                                               (eglot-trx-jdtls-itest--docview-text)))
                     30))
            (let ((text (eglot-trx-jdtls-itest--docview-text))
                  (subject (eglot-trx-docview--view-subject
                            eglot-trx-docview--following)))
              (should (string-search "\nJavadoc\nlocal JDK documentation" text))
              (should-not (string-search "by locale" text))
              (should (equal (plist-get (plist-get subject :javadoc) :module)
                             "java.base"))
              (should (member "String.toUpperCase" (plist-get subject :names))))
            ;; A method of the project, from its built documentation.
            (eglot-trx-jdtls-itest--visit dir "Main.java")
            (eglot-trx-jdtls-itest--goto "area()")
            (eglot-trx-docview-display)
            (should (eglot-trx-jdtls-itest--wait
                     (lambda () (string-search "The area of the shape."
                                               (eglot-trx-jdtls-itest--docview-text)))
                     30))
            (should (string-search "\nJavadoc\nproject documentation"
                                   (eglot-trx-jdtls-itest--docview-text))))
        (when-let* ((buffer (get-buffer "*eglot-trx-docs*")))
          (kill-buffer buffer))))))

(provide 'eglot-trx-jdtls-integration)
;;; eglot-trx-jdtls-integration.el ends here
