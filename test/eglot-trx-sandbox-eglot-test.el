;;; eglot-trx-sandbox-eglot-test.el --- Unit tests for sandboxed servers  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of how servers get their profiles.  That they work with them is
;; tested by `make test-integration-sandbox'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'eglot-trx-sandbox-eglot)

(ert-deftest eglot-trx-sandbox-eglot-test-servers ()
  "Servers are recognized by their commands."
  (pcase-dolist (`(,command ,profile)
                 '((("rust-analyzer") eglot-trx-rust-analyzer)
                   (("rustup" "run" "stable" "rust-analyzer") eglot-trx-rust-analyzer)
                   (("/opt/bin/gopls" "-remote=auto") eglot-trx-gopls)
                   (("clangd-19" "--log=error") eglot-trx-clangd)
                   (("ty" "server") eglot-trx-ty) (("uvx" "ty" "server") eglot-trx-ty)
                   (("ty" "check") nil) (("zuban" "server") eglot-trx-zuban)
                   (("tsc" "--lsp" "--stdio") eglot-trx-typescript)
                   (("tsc" "--watch") nil)
                   (("jdtls" "-data" "x") eglot-trx-jdtls)
                   (("java" "-jar" "/x/org.eclipse.equinox.launcher_1.7.jar") eglot-trx-jdtls)
                   (("stratalsp") eglot-trx-stratalsp)
                   (("pylsp") nil) (("my-gopls") nil)))
    (should (eq profile (eglot-trx-sandbox-server-profile command))))
  (let ((eglot-trx-sandbox-servers nil))
    (should-not (eglot-trx-sandbox-server-profile '("gopls")))))

(ert-deftest eglot-trx-sandbox-eglot-test-profiles ()
  "There is a valid profile for each server, without undue access."
  (let ((quicksand-profiles nil))
    (pcase-dolist (`(,name . ,_) eglot-trx-sandbox-servers)
      (ert-info ((symbol-name name))
        (let ((profile (quicksand-profile name)))
          ;; All that is not enforced is accepted.
          (dolist (backend '(bwrap sandbox-exec))
            (when (and (or (eq backend 'sandbox-exec) (executable-find "bwrap"))
                       (quicksand-seccomp-architecture)
                       ;; On macOS, programs can connect to others there.
                       (not (and (eq backend 'sandbox-exec) (eq name 'eglot-trx-jdtls))))
              (cl-letf (((symbol-function 'display-warning)
                         (lambda (_ message &rest _) (ert-fail message))))
                (quicksand--check-support name profile backend))))
          (should (plist-get profile :home))
          (should (memq (plist-get profile :network) '(nil loopback)))
          (should (eq (plist-get profile :project)
                      (if (eq name 'eglot-trx-jdtls) 'write 'read)))
          ;; Directories known to have credentials.
          (let ((process-environment (cons "HOME=/h" process-environment)))
            (setenv "CARGO_HOME") (setenv "GOPATH")
            (dolist (path (quicksand--expand-paths
                           (quicksand--resolve-paths
                            (append (plist-get profile :read)
                                    (plist-get profile :write))
                            nil nil)
                           'bwrap))
              (dolist (secret '("/h/.cargo/credentials.toml"
                                "/h/.m2/settings.xml" "/h/.ssh/id"
                                "/h/.netrc" "/h/.gradle/gradle.properties"
                                "/h/.config/gh/hosts.yml" "/h/.npmrc"))
                (should-not (string-prefix-p (file-name-as-directory path)
                                             secret))))))))))

(ert-deftest eglot-trx-sandbox-eglot-test-command ()
  "Eglot gets sandboxed commands, which are still recognized."
  (let ((was-on eglot-trx-sandbox-mode)
        (eglot-withhold-process-id nil)
        (quicksand-backend 'bwrap)
        (default-directory "/p/"))
    (cl-letf (((symbol-function 'quicksand-command)
               (lambda (name command &rest args)
                 (should (equal args '(:project "/p/" :external nil)))
                 `("env" ,(symbol-name name) "/x/ty" "server" ,@command)))
              ((symbol-function 'jsonrpc--process) (lambda (_) 'process)))
      (unwind-protect
          (progn
            (eglot-trx-sandbox-mode 1)
            (let ((command (eglot--cmd '("gopls" "serve"))))
              (should (equal command '("env" "eglot-trx-gopls" "/x/ty" "server"
                                       "gopls" "serve")))
              (should eglot-withhold-process-id)
              (cl-letf (((symbol-function 'process-command)
                         ;; Processes have a copy.
                         (lambda (_) (copy-sequence command))))
                (should (equal (eglot-trx-server-command 'server)
                               '("gopls" "serve")))
                (should (eglot-trx-server-command-p 'server "gopls" "serve"))
                (should-not (eglot-trx-server-command-p 'server "ty" "server"))))
            ;; Other servers, and those elsewhere.
            (setq eglot-withhold-process-id nil)
            (should (equal (eglot--cmd '("pylsp")) '("pylsp")))
            (let ((quicksand-backend 'none))
              (should (equal (eglot--cmd '("gopls")) '("gopls"))))
            (let ((default-directory "/ssh:host:/p/"))
              (should (string-search "gopls"
                                     (car (last (eglot--cmd '("gopls"))))))
              (should-not (member "env" (eglot--cmd '("gopls")))))
            (should-not eglot-withhold-process-id)
            (eglot-trx-sandbox-mode -1)
            (should (equal (eglot--cmd '("gopls")) '("gopls"))))
        (eglot-trx-sandbox-mode (if was-on 1 -1))))))

(cl-defmethod project-root ((_ (head eglot-trx-test))) "/p/")
(cl-defmethod project-external-roots ((_ (head eglot-trx-test)))
  '("/lib/" "/ssh:host:/lib/"))

(ert-deftest eglot-trx-sandbox-eglot-test-project ()
  "Servers get the directories that project.el says a project has."
  (let ((quicksand-backend 'bwrap)
        (default-directory "/p/")
        arguments)
    (cl-letf (((symbol-function 'quicksand-command)
               (lambda (_ command &rest args) (setq arguments args) command)))
      (eglot-trx-sandbox--eglot-connect
       (lambda (_modes project &rest _)
         (let ((default-directory (project-root project)))
           (eglot-trx-sandbox--eglot-cmd '("gopls"))))
       '(go-mode) '(eglot-trx-test) 'class '("gopls") '("go"))
      (should (equal arguments '(:project "/p/" :external ("/lib/"))))
      (should-not eglot-trx-sandbox--project))))

(ert-deftest eglot-trx-sandbox-eglot-test-tool-command ()
  "Commands besides servers are sandboxed if the mode is on."
  (let ((quicksand-backend 'bwrap)
        (eglot-trx-sandbox-mode t)
        (project-find-functions (list (lambda (_) '(eglot-trx-test))))
        (default-directory "/p/sub/")
        arguments)
    (cl-letf (((symbol-function 'quicksand-command)
               (lambda (&rest args) (setq arguments args) '("env" "x"))))
      (let ((command (eglot-trx-sandbox-tool-command 'eglot-trx-go-doc '("go" "doc"))))
        (should (equal command '("env" "x")))
        (should (equal (eglot-trx--command-sandbox command)
                       '(eglot-trx-go-doc "go" "doc"))))
      (should (equal arguments '(eglot-trx-go-doc ("go" "doc") :project "/p/"
                                        :external ("/lib/")
                                        :directory "/p/sub/")))
      (eglot-trx-sandbox-tool-command 'eglot-trx-stratalsp-dump '("s"))
      (should (equal arguments '(eglot-trx-stratalsp-dump ("s"))))
      (setq arguments nil)
      (let ((default-directory "/ssh:host:/p/"))
        (should (equal (eglot-trx-sandbox-tool-command 'eglot-trx-go-doc '("go")) '("go"))))
      (let ((quicksand-backend 'none))
        (should (equal (eglot-trx-sandbox-tool-command 'eglot-trx-go-doc '("go")) '("go"))))
      (let ((eglot-trx-sandbox-mode nil))
        (should (equal (eglot-trx-sandbox-tool-command 'eglot-trx-go-doc '("go")) '("go"))))
      (should-not arguments))))

(ert-deftest eglot-trx-sandbox-eglot-test-tool-profiles ()
  "Commands follow changes to their servers' profiles, and see no more."
  (let ((quicksand-profiles '((eglot-trx-gopls :read ("/x")))))
    (should (member "/x" (plist-get (quicksand-profile 'eglot-trx-go-doc) :read)))
    (should-not (plist-get (quicksand-profile 'eglot-trx-go-doc) :network))
    (should-not (plist-get (quicksand-profile 'eglot-trx-stratalsp-dump) :project))))

(ert-deftest eglot-trx-sandbox-eglot-test-cargo-lock ()
  "Cargo.lock exists for crates only, and is not somewhere else."
  (let ((dir (file-truename (make-temp-file "eglot-trx-test" t))))
    (unwind-protect
        (let ((lock (expand-file-name "Cargo.lock" dir)))
          (should-not (eglot-trx-sandbox--cargo-lock nil))
          (should-not (eglot-trx-sandbox--cargo-lock dir))
          (should-not (file-exists-p lock))
          (write-region "" nil (expand-file-name "Cargo.toml" dir))
          (should (equal (eglot-trx-sandbox--cargo-lock dir) (list lock)))
          (write-region "x" nil lock)
          (should (eglot-trx-sandbox--cargo-lock dir))
          (should (= 1 (file-attribute-size (file-attributes lock))))
          (delete-file lock)
          (make-symbolic-link "/tmp/eglot-trx-elsewhere" lock)
          (should-not (eglot-trx-sandbox--cargo-lock dir))
          (should-not (file-exists-p "/tmp/eglot-trx-elsewhere")))
      (delete-directory dir t))))

(provide 'eglot-trx-sandbox-eglot-test)
;;; eglot-trx-sandbox-eglot-test.el ends here
