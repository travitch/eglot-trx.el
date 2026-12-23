;;; eglot-trx-ignores-test.el --- Tests for eglot-trx's ignores  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of eglot-trx-ignores.el (the resolver and the project.el
;; integration), of the `ignores' extension and of the server
;; settings computed from the ignores.  Projects are built in
;; temporary directories; tests using Git are skipped without it.

;;; Code:

(require 'ert)
(require 'eglot-trx)
(require 'eglot-trx-ignores)
(require 'eglot-trx-ignores-eglot)
(require 'eglot-trx-diagnostics)
(require 'eglot-trx-rust-analyzer)
(require 'eglot-trx-jdtls)
(require 'eglot-trx-gopls)

(defmacro eglot-trx-ignores-test--with-tree (var files &rest body)
  "Run BODY with VAR bound to a temporary directory holding FILES.
FILES is a list of file names relative to it, or (NAME CONTENTS); a
name ending in / is a directory.  The ignores' cache is emptied and
`eglot-trx-ignores-mode' turned on, then restored."
  (declare (indent 2) (debug t))
  `(let* ((,var (file-name-as-directory
                 (file-truename (make-temp-file "eglot-trx-ign" t))))
          (was eglot-trx-ignores-mode)
          (eglot-trx-ignores--cache (make-hash-table :test #'equal))
          (eglot-trx-ignores-rules nil)
          (eglot-trx-ignores-extra nil)
          (eglot-trx-ignores-subroots nil)
          (eglot-trx-ignores-scan-depth 2)
          (project-vc-ignores nil)
          (project-vc-extra-root-markers '(".project"))
          (project-vc-cache-timeout 0)
          (project-vc-non-essential-cache-timeout 0))
     (unwind-protect
         (progn
           (dolist (f ,files)
             (let* ((name (if (consp f) (car f) f))
                    (path (expand-file-name name ,var)))
               (if (string-suffix-p "/" name)
                   (make-directory path t)
                 (make-directory (file-name-directory path) t)
                 (with-temp-file path
                   (when (consp f) (insert (cadr f)))))))
           (eglot-trx-ignores-mode 1)
           ,@body)
       (eglot-trx-ignores-mode (if was 1 -1))
       (delete-directory ,var t))))

(defun eglot-trx-ignores-test--files (project &optional dirs)
  "Return PROJECT's files in DIRS, relative to its root, sorted."
  (let ((root (project-root project)))
    (sort (mapcar (lambda (f) (file-relative-name f root))
                  (project-files project dirs))
          #'string<)))

(defun eglot-trx-ignores-test--git (dir &rest args)
  "Run git with ARGS in DIR."
  (let ((default-directory dir))
    (apply #'call-process "git" nil nil nil args)))

(defconst eglot-trx-ignores-test--multi
  '(".project"
    "api/Cargo.toml" "api/src/main.rs" "api/target/debug/x"
    "web/package.json" "web/src/a.ts" "web/dist/o.js"
    "web/node_modules/pkg/package.json" "web/node_modules/pkg/i.js"
    "web/node_modules/pkg/node_modules/dep/package.json"
    "lib/pyproject.toml" "lib/m.py" "lib/build/b.py" "lib/src/build/keep.py"
    "lib/__pycache__/m.pyc")
  "A project spanning several languages, below its root.")

;;;; Patterns

(ert-deftest eglot-trx-ignores-test-glob-regexp ()
  "Globs are translated to regexps on file names."
  (cl-flet ((m (glob name)
              (string-match-p (concat "\\`" (eglot-trx-ignores--glob-regexp glob)
                                      "\\'")
                              name)))
    (should (m "cmake-build-*" "cmake-build-debug"))
    (should-not (m "cmake-build-*" "cmake-build-a/b"))
    (should (m "a/**/b" "a/b"))
    (should (m "a/**/b" "a/x/y/b"))
    (should (m "f?o" "foo"))
    (should (m "[!a]x" "bx"))
    (should-not (m "[!a]x" "ax"))
    (should (m "a.b" "a.b"))
    (should-not (m "a.b" "axb"))))

(ert-deftest eglot-trx-ignores-test-entry-regexp ()
  "Anchored patterns match below their anchor, others anywhere."
  (let ((re (eglot-trx-ignores--compile
             '(("/p/api/" . "target/") (nil . "node_modules/")
               (nil . "*.egg-info/") (nil . "notes.txt")))))
    (should (string-match-p re "/p/api/target/"))
    (should (string-match-p re "/p/api/target/debug/x"))
    (should-not (string-match-p re "/p/target/x"))
    (should-not (string-match-p re "/p/api/targets/x"))
    (should (string-match-p re "/p/web/node_modules/"))
    (should (string-match-p re "/p/node_modules/a/b.js"))
    ;; Directory patterns do not match files of that name.
    (should-not (string-match-p re "/p/web/node_modules"))
    (should (string-match-p re "/p/lib/x.egg-info/PKG-INFO"))
    (should (string-match-p re "/p/notes.txt"))
    (should-not (string-match-p re "/p/notes.txt.bak"))))

;;;; Resolution

(ert-deftest eglot-trx-ignores-test-subroots-and-patterns ()
  "Rules apply in the subroots found by the scan, relative to them."
  (eglot-trx-ignores-test--with-tree dir eglot-trx-ignores-test--multi
    (let* ((pr (project-current nil dir))
           (subroots (mapcar (lambda (d) (file-relative-name d dir))
                             (eglot-trx-ignores-subroots pr)))
           (pats (eglot-trx-ignores-for pr)))
      (should (equal (sort subroots #'string<) '("./" "api/" "lib/" "web/")))
      (should (member "./api/target/" pats))
      (should (member "./web/dist/" pats))
      (should (member "./lib/build/" pats))
      (should (member "node_modules/" pats))
      (should-not (member "./target/" pats))
      (should-not (member "./build/" pats)))))

(ert-deftest eglot-trx-ignores-test-scan-prunes-ignored ()
  "Ignored directories are not entered, so their markers count for nothing."
  (eglot-trx-ignores-test--with-tree dir eglot-trx-ignores-test--multi
    (let ((eglot-trx-ignores-scan-depth 6))
      (should-not
       (cl-some (lambda (d) (string-search "node_modules" d))
                (eglot-trx-ignores-subroots (project-current nil dir)))))))

(ert-deftest eglot-trx-ignores-test-negation ()
  "A \"!\" pattern removes a pattern where its rule applies."
  (eglot-trx-ignores-test--with-tree dir eglot-trx-ignores-test--multi
    (let ((eglot-trx-ignores-rules '(("pyproject.toml" "!./build/")
                                     (t "!node_modules/")))
          (pr (project-current nil dir)))
      (should-not (member "./lib/build/" (eglot-trx-ignores-for pr)))
      (should-not (member "node_modules/" (eglot-trx-ignores-for pr)))
      (should (member "./api/target/" (eglot-trx-ignores-for pr))))))

(ert-deftest eglot-trx-ignores-test-function-rules ()
  "Markers and patterns may be functions of the directory."
  (eglot-trx-ignores-test--with-tree dir '(".project" "x/MARK" "x/gen/a")
    (let ((eglot-trx-ignores-rules
           `((,(lambda (d) (file-exists-p (expand-file-name "MARK" d)))
              . ,(lambda (_d) '("./gen/")))))
          (pr (project-current nil dir)))
      (should (member "./x/gen/" (eglot-trx-ignores-for pr))))))

(ert-deftest eglot-trx-ignores-test-explicit-subroots-and-extra ()
  "Dir-local subroots and extra patterns; `project-vc-ignores' adds to them."
  (eglot-trx-ignores-test--with-tree dir
      '(".project" "deep/a/b/Cargo.toml" "deep/a/b/target/x" "scratch/y"
        ("lib/pyproject.toml" "") "lib/build/z"
        (".dir-locals.el"
         "((nil . ((eglot-trx-ignores-subroots . (\"deep/*/b/\"))
          (eglot-trx-ignores-scan-depth . 1)
          (eglot-trx-ignores-extra . (\"./scratch/\" \"!./lib/build/\"))
          (project-vc-ignores . (\"./other/\")))))"))
    (let* ((pr (project-current nil dir))
           (pats (eglot-trx-ignores-for pr)))
      (should (member "./deep/a/b/target/" pats))
      (should (member "./scratch/" pats))
      (should (member "./other/" pats))
      (should-not (member "./lib/build/" pats))
      (should (equal (eglot-trx-ignores-test--files pr)
                     '(".dir-locals.el" ".project" "deep/a/b/Cargo.toml"
                       "lib/build/z" "lib/pyproject.toml"))))))

(ert-deftest eglot-trx-ignores-test-relative-to-dir ()
  "Patterns are given relative to the directory asked about."
  (eglot-trx-ignores-test--with-tree dir eglot-trx-ignores-test--multi
    (let* ((pr (project-current nil dir))
           (pats (eglot-trx-ignores-for pr (expand-file-name "api" dir))))
      (should (member "./target/" pats))
      (should (member "node_modules/" pats))
      (should-not (cl-some (lambda (p) (string-search "web" p)) pats)))))

(ert-deftest eglot-trx-ignores-test-cache ()
  "Results are cached until refreshed, or the rules change."
  (eglot-trx-ignores-test--with-tree dir '(".project" "a/Cargo.toml")
    (let ((pr (project-current nil dir)))
      (should (member "./a/target/" (eglot-trx-ignores-for pr)))
      (make-directory (expand-file-name "b" dir))
      (with-temp-file (expand-file-name "b/Cargo.toml" dir))
      (should-not (member "./b/target/" (eglot-trx-ignores-for pr)))
      (eglot-trx-ignores-refresh)
      (should (member "./b/target/" (eglot-trx-ignores-for pr)))
      (setq eglot-trx-ignores-rules '(("Cargo.toml" "./out/")))
      (should (member "./b/out/" (eglot-trx-ignores-for pr))))))

(ert-deftest eglot-trx-ignores-test-stale-while-recomputing ()
  "Expired ignores are still used, and computed again later."
  (eglot-trx-ignores-test--with-tree dir '(".project" "a/Cargo.toml")
    (let* ((pr (project-current nil dir))
           (root (eglot-trx-ignores--root pr))
           (eglot-trx-ignores--recompute-timers (make-hash-table :test #'equal))
           (eglot-trx-ignores-refresh-hook nil)
           (refreshed 0)
           (computed 0))
      (add-hook 'eglot-trx-ignores-refresh-hook (lambda () (cl-incf refreshed)))
      (advice-add 'eglot-trx-ignores--compute :before
                  (lambda (&rest _) (cl-incf computed))
                  '((name . eglot-trx-ignores-test)))
      (unwind-protect
          (progn
            (should (member "./a/target/" (eglot-trx-ignores-for pr)))
            (should (= computed 1))
            (make-directory (expand-file-name "b" dir))
            (with-temp-file (expand-file-name "b/Cargo.toml" dir))
            ;; Expired: the old ignores, and a recomputation pending.
            (setf (eglot-trx-ignores--resolution-time
                   (gethash root eglot-trx-ignores--cache))
                  0)
            (should-not (member "./b/target/" (eglot-trx-ignores-for pr)))
            (should-not (member "./b/target/" (eglot-trx-ignores-for pr)))
            (should (= computed 1))
            (should (= (hash-table-count eglot-trx-ignores--recompute-timers) 1))
            (let ((timer (gethash root eglot-trx-ignores--recompute-timers)))
              (should (timerp timer))
              ;; Run it now.
              (cancel-timer timer)
              (funcall (timer--function timer)))
            (should (= computed 2))
            (should (= refreshed 1))
            (should (zerop (hash-table-count
                            eglot-trx-ignores--recompute-timers)))
            (should (member "./b/target/" (eglot-trx-ignores-for pr)))
            ;; Computing the same ignores again runs no hook.
            (eglot-trx-ignores--recompute pr)
            (should (= computed 3))
            (should (= refreshed 1))
            ;; Synchronously, when asked.
            (make-directory (expand-file-name "c" dir))
            (with-temp-file (expand-file-name "c/Cargo.toml" dir))
            (setf (eglot-trx-ignores--resolution-time
                   (gethash root eglot-trx-ignores--cache))
                  0)
            (let ((eglot-trx-ignores--synchronous t))
              (should (member "./c/target/" (eglot-trx-ignores-for pr))))
            (should (= refreshed 2))
            (should (zerop (hash-table-count
                            eglot-trx-ignores--recompute-timers)))
            ;; Refreshing cancels a pending recomputation.
            (setf (eglot-trx-ignores--resolution-time
                   (gethash root eglot-trx-ignores--cache))
                  0)
            (eglot-trx-ignores-for pr)
            (should (= (hash-table-count eglot-trx-ignores--recompute-timers) 1))
            (eglot-trx-ignores-refresh)
            (should (zerop (hash-table-count
                            eglot-trx-ignores--recompute-timers))))
        (advice-remove 'eglot-trx-ignores--compute 'eglot-trx-ignores-test)
        (eglot-trx-ignores--cancel-recomputes)))))

(ert-deftest eglot-trx-ignores-test-listing ()
  "Directories are told apart from files, and each is listed once."
  (eglot-trx-ignores-test--with-tree dir '("sub/" "file")
    (make-symbolic-link (expand-file-name "sub" dir) (expand-file-name "link" dir))
    (pcase-let ((`(,names . ,subdirs) (eglot-trx-ignores--listing dir)))
      (should (equal (sort names) '("." ".." "file" "link" "sub")))
      (should (equal (sort subdirs) '("." ".." "link" "sub"))))
    (should-not (eglot-trx-ignores--listing (expand-file-name "none/" dir)))
    (let ((eglot-trx-ignores--listings (make-hash-table :test #'equal)))
      (eglot-trx-ignores--listing dir)
      (with-temp-file (expand-file-name "new" dir))
      (should-not (member "new" (eglot-trx-ignores--dir-names dir))))))

;;;; project.el integration

(ert-deftest eglot-trx-ignores-test-project-files-vc-less ()
  "A root without VC, found by a marker, is listed without ignored files.
Nested repositories' own ignore files are used too."
  (skip-unless (executable-find "git"))
  (eglot-trx-ignores-test--with-tree dir
      (append eglot-trx-ignores-test--multi
              '(("api/.gitignore" "/secret/\n") "api/secret/s"))
    (eglot-trx-ignores-test--git (expand-file-name "api" dir) "init" "-q")
    (let ((pr (project-current nil dir)))
      (should (equal (nth 1 pr) nil))
      (should (equal (eglot-trx-ignores-test--files pr)
                     '(".project" "api/.gitignore" "api/Cargo.toml"
                       "api/src/main.rs" "lib/m.py" "lib/pyproject.toml"
                       "lib/src/build/keep.py" "web/package.json"
                       "web/src/a.ts")))
      (eglot-trx-ignores-mode -1)
      (should (member "web/node_modules/pkg/i.js"
                      (eglot-trx-ignores-test--files pr))))))

(ert-deftest eglot-trx-ignores-test-project-files-git ()
  "In a Git project, untracked ignored directories are not listed.
This also checks that project.el still reads `project-vc-ignores'
with `project--value-in-dir', which `eglot-trx-ignores-mode' advises."
  (skip-unless (executable-find "git"))
  (eglot-trx-ignores-test--with-tree dir
      (remove ".project" eglot-trx-ignores-test--multi)
    (eglot-trx-ignores-test--git dir "init" "-q")
    (let ((pr (project-current nil dir)))
      (should (eq (nth 1 pr) 'Git))
      (should (equal (eglot-trx-ignores-test--files pr)
                     '("api/Cargo.toml" "api/src/main.rs" "lib/m.py"
                       "lib/pyproject.toml" "lib/src/build/keep.py"
                       "web/package.json" "web/src/a.ts")))
      ;; A subdirectory, as Eglot lists for a watcher's base path.
      (should (equal (eglot-trx-ignores-test--files
                      pr (list (expand-file-name "web" dir)))
                     '("web/package.json" "web/src/a.ts")))
      ;; A dir-local `project-vc-ignores' adds to the ignores.
      (with-temp-file (expand-file-name ".dir-locals.el" dir)
        (insert "((nil . ((project-vc-ignores . (\"./lib/src/\")))))"))
      (eglot-trx-ignores-refresh)
      (should (equal (eglot-trx-ignores-test--files pr)
                     '(".dir-locals.el" "api/Cargo.toml" "api/src/main.rs"
                       "lib/m.py" "lib/pyproject.toml" "web/package.json"
                       "web/src/a.ts"))))))

(ert-deftest eglot-trx-ignores-test-root-below-git-top ()
  "Git anchors patterns at the top of the work tree, not the project root."
  (skip-unless (executable-find "git"))
  (eglot-trx-ignores-test--with-tree dir
      '("sub/.project" "sub/Cargo.toml" "sub/src/a.rs" "sub/target/x")
    (eglot-trx-ignores-test--git dir "init" "-q")
    (let ((pr (project-current nil (expand-file-name "sub" dir))))
      (should (equal (file-name-as-directory (project-root pr))
                     (expand-file-name "sub/" dir)))
      (should (equal (eglot-trx-ignores-test--files pr)
                     '(".project" "Cargo.toml" "src/a.rs"))))))

(defun eglot-trx-ignores-test--custom-root (dir)
  "A custom project backend: DIR is in a project if it contains .custom."
  (when-let* ((root (locate-dominating-file dir ".custom")))
    (cons 'eglot-trx-test-custom root)))

(cl-defmethod project-root ((p (head eglot-trx-test-custom)))
  (cdr p))

(cl-defmethod eglot-trx-ignores-subroots ((p (head eglot-trx-test-custom)))
  (list (cdr p) (expand-file-name "far/away/" (cdr p))))

(ert-deftest eglot-trx-ignores-test-custom-backend ()
  "Custom backends choose their subroots; the default `project-files' works."
  (eglot-trx-ignores-test--with-tree dir
      '(".custom" "far/away/Cargo.toml" "far/away/target/x" "far/away/src/a.rs")
    (let* ((project-find-functions (list #'eglot-trx-ignores-test--custom-root))
           (eglot-trx-ignores-scan-depth 0)
           (pr (project-current nil dir)))
      (should (member "./far/away/target/" (project-ignores pr dir)))
      (should (equal (eglot-trx-ignores-test--files pr)
                     '(".custom" "far/away/Cargo.toml" "far/away/src/a.rs"))))))

(ert-deftest eglot-trx-ignores-test-mode-off ()
  "With the mode off, project.el is unaffected."
  (eglot-trx-ignores-test--with-tree dir eglot-trx-ignores-test--multi
    (eglot-trx-ignores-mode -1)
    (let ((pr (project-current nil dir)))
      (should-not (member "node_modules/" (project-ignores pr dir)))
      (should (member "api/target/debug/x"
                      (eglot-trx-ignores-test--files pr))))))

;;;; The ignores extension

(defmacro eglot-trx-ignores-test--with-ignored (regexp &rest body)
  "Run BODY with files matching REGEXP ignored for every server."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'eglot-trx-ignores-server-ignored-p)
              (lambda (_server file) (string-match-p ,regexp file))))
     ,@body))

(ert-deftest eglot-trx-ignores-test-filter-event ()
  "Events about ignored files are dropped; renames across become one side."
  (eglot-trx-ignores-test--with-ignored "/ign/"
    (let (seen)
      (cl-flet ((send (ev) (eglot-trx-ignores--filter-event
                            'srv (lambda (e) (push e seen)) ev)))
        (send '(d created "/p/ign/a"))
        (send '(d changed "/p/ok/a"))
        (send '(d renamed "/p/ok/a" "/p/ign/a"))
        (send '(d renamed "/p/ign/a" "/p/ok/b"))
        (send '(d renamed "/p/ign/a" "/p/ign/b"))
        (send '(d renamed "/p/ok/a" "/p/ok/b")))
      (should (equal (nreverse seen)
                     '((d changed "/p/ok/a")
                       (d deleted "/p/ok/a")
                       (d created "/p/ok/b")
                       (d renamed "/p/ok/a" "/p/ok/b")))))))

(ert-deftest eglot-trx-ignores-test-add-watch ()
  "Eglot's watch callbacks skip ignored directories, now and later."
  (eglot-trx-ignores-test--with-ignored "/ign/"
    (let* ((eglot-trx-ignores--watch-callbacks
            (make-hash-table :test #'eq :weakness 'key))
           (added nil)
           (orig (lambda (file _flags cb) (push (cons file cb) added) file))
           (callback (lambda (_e) nil))
           (other (lambda (_e) nil)))
      ;; While Eglot sets up its watches, its callback is recorded.
      (let ((eglot-trx-ignores--watching 'srv))
        (should (equal (eglot-trx-ignores--add-watch-advice
                        orig "/p/ok" nil callback)
                       "/p/ok"))
        (should-not (eglot-trx-ignores--add-watch-advice
                     orig "/p/ign" nil callback)))
      ;; Watches added later, for created directories, are filtered too.
      (should-not (eglot-trx-ignores--add-watch-advice
                   orig "/p/ign/sub" nil callback))
      (should (eglot-trx-ignores--add-watch-advice orig "/p/new" nil callback))
      ;; Watches of others are untouched.
      (should (eglot-trx-ignores--add-watch-advice orig "/p/ign" nil other))
      (should (equal (mapcar #'car added) '("/p/ign" "/p/new" "/p/ok")))
      (should (eq (cdr (car added)) other))
      (should-not (eq (cdr (cadr added)) callback)))))

(ert-deftest eglot-trx-ignores-test-server-ignored-p ()
  "Files are checked under the project root and its true name."
  (eglot-trx-ignores-test--with-tree dir eglot-trx-ignores-test--multi
    (let ((pr (project-current nil dir))
          (link (concat (make-temp-name
                         (expand-file-name "eglot-trx-link" temporary-file-directory))
                        "/")))
      (make-symbolic-link (directory-file-name dir) (directory-file-name link))
      (unwind-protect
          (let ((lpr (project-current nil link)))
            (cl-letf (((symbol-function 'eglot-trx-enabled-for-server-p)
                       (lambda (name _s) (eq name 'ignores)))
                      ((symbol-function 'eglot--project) (lambda (_s) lpr))
                      ((symbol-function 'eglot--trueroot) (lambda (_s) dir)))
              (should (eglot-trx-ignores-server-ignored-p
                       'srv (concat link "api/target/debug/x")))
              (should (eglot-trx-ignores-server-ignored-p
                       'srv (concat dir "api/target/debug/x")))
              (should-not (eglot-trx-ignores-server-ignored-p
                           'srv (concat dir "api/src/main.rs"))))
            (ignore pr))
        (delete-file (directory-file-name link))))))

(ert-deftest eglot-trx-ignores-test-workspace-diagnostics ()
  "Workspace diagnostics of ignored files are dropped."
  (eglot-trx-ignores-test--with-ignored "/gen/"
    (cl-letf (((symbol-function 'eglot--managed-buffers) #'ignore))
      (let* ((flymake-list-only-diagnostics nil)
             (eglot-trx-diagnostics--reports (make-hash-table :test #'eq))
             (diag '(:range (:start (:line 0 :character 0)
                             :end (:line 0 :character 1))
                     :severity 1 :message "m"))
             (n (eglot-trx-diagnostics--store
                 'srv (vector `(:uri "file:///p/gen/a.rs" :kind "full"
                                :items ,(vector diag))
                              `(:uri "file:///p/src/a.rs" :kind "full"
                                :items ,(vector diag))))))
        (should (= n 1))
        (should (equal (mapcar #'car flymake-list-only-diagnostics)
                       '("/p/src/a.rs")))))))

;;;; Server settings

(defmacro eglot-trx-ignores-test--with-patterns (patterns &rest body)
  "Run BODY with PATTERNS the ignores of every server, rooted at /p/."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'eglot-trx-ignores-for)
              (lambda (&rest _) ,patterns))
             ((symbol-function 'eglot--project)
              (lambda (_) '(transient . "/p/"))))
     ,@body))

(ert-deftest eglot-trx-ignores-test-server-patterns ()
  (eglot-trx-ignores-test--with-patterns '("./a/target/" "node_modules/")
    (should (equal (eglot-trx-ignores-server-patterns 'srv)
                   '((t . "a/target/") (nil . "node_modules/"))))))

(ert-deftest eglot-trx-ignores-test-rust-analyzer ()
  "rust-analyzer gets the directories at fixed places, without globs."
  (eglot-trx-ignores-test--with-patterns
      '("./a/target/" "./cmake-build-*/" "node_modules/")
    (should (equal (eglot-trx-rust-analyzer--exclude-dirs 'srv)
                   ["a/target"]))))

(ert-deftest eglot-trx-ignores-test-jdtls ()
  "jdtls gets its defaults, plus absolute or any-directory globs."
  (eglot-trx-ignores-test--with-patterns
      '("./a/target/" "*.egg-info/" "notes.txt")
    (should (equal (eglot-trx-jdtls--import-exclusions 'srv)
                   ["**/node_modules/**" "**/.metadata/**"
                    "**/archetype-resources/**" "**/META-INF/maven/**"
                    "/p/a/target/**" "**/*.egg-info/**" "**/notes.txt"]))))

(ert-deftest eglot-trx-ignores-test-gopls ()
  "gopls gets directory filters it can express."
  (eglot-trx-ignores-test--with-patterns
      '("./vendor/" "./a/**/gen/" "node_modules/" ".cache/clangd/"
        "cmake-build-*/" "notes.txt")
    (should (equal (eglot-trx-gopls--directory-filters 'srv)
                   ["-**/node_modules" "-vendor" "-a/**/gen"
                    "-**/.cache/clangd"]))))

(provide 'eglot-trx-ignores-test)
;;; eglot-trx-ignores-test.el ends here
