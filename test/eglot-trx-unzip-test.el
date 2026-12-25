;;; eglot-trx-unzip-test.el --- Unit tests for sandboxed unzip  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of extracting files of archives.  Those that confine unzip are
;; skipped if there is no sandbox that works here.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'eglot-trx-unzip)
(require 'eglot-trx-sandbox-test)

(defmacro eglot-trx-unzip-test--with (dir jar &rest body)
  "Run BODY with DIR a directory and JAR an archive in it."
  (declare (indent 2) (debug t))
  `(let* ((,dir (file-name-as-directory (make-temp-file "eglot-trx-unzip" t)))
          (,jar (expand-file-name "a b.jar" ,dir)))
     (skip-unless (and (executable-find "zip") (executable-find "unzip")))
     (unwind-protect
         (progn
           (make-directory (expand-file-name "m/demo" ,dir) t)
           (let ((coding-system-for-write 'binary))
             (write-region "caf\303\251\r\n\0\377" nil
                           (expand-file-name "m/demo/x" ,dir) nil 'silent)
             (write-region "" nil (expand-file-name "m/empty" ,dir) nil 'silent)
             (write-region (make-string 3000000 0) nil
                           (expand-file-name "m/bomb" ,dir) nil 'silent))
           (let ((default-directory ,dir))
             (should (eql 0 (call-process "zip" nil nil nil "-q" "-r" ,jar "m"))))
           ,@body)
       (eglot-trx-sandbox-run-stop-all)
       (delete-directory ,dir t))))

(defun eglot-trx-unzip-test--get (jar &rest patterns)
  "Return (STATUS DATA) for PATTERNS in JAR."
  (let (result)
    (eglot-trx-unzip "unzip" jar patterns (lambda (&rest args) (setq result args)))
    (should-not result)
    (eglot-trx-sandbox-test--wait (lambda () result))))

(defun eglot-trx-unzip-test--check (jar)
  "Check what is extracted from JAR."
  (cl-flet ((get (&rest patterns)
              (apply #'eglot-trx-unzip-test--get jar patterns)))
    (should (equal (get "m/demo/x") '(ok "caf\303\251\r\n\0\377")))
    (should (equal (get "demo/x" "*/demo/x") '(ok "caf\303\251\r\n\0\377")))
    (should (equal (get "demo/y" "*/demo/y") '(ok nil)))
    (should (equal (get "m/empty") '(ok nil)))
    (should (= 3000000 (length (cadr (get "m/bomb")))))
    (let ((eglot-trx-unzip-max-size 1000000))
      (should (string-search "wrote too much" (cadr (get "m/bomb")))))
    ;; Not an archive.
    (write-region "junk" nil jar nil 'silent)
    (should (eq 'error (car (get "m/demo/x"))))
    (should-not eglot-trx-sandbox-run--runs)))

(ert-deftest eglot-trx-unzip-test-unconfined ()
  "Files are extracted without a sandbox."
  (let ((eglot-trx-sandbox-backend 'none))
    (eglot-trx-unzip-test--with _dir jar
      (eglot-trx-unzip-test--check jar))))

(ert-deftest eglot-trx-unzip-test-sandboxed ()
  "Files are extracted in the sandbox, whose failures are errors."
  (skip-unless (eglot-trx-sandbox-test--works-p))
  (let ((eglot-trx-sandbox-backend 'auto))
    (eglot-trx-unzip-test--with dir jar
      ;; Sandboxes that do not start: bubblewrap's status is 1.
      (let ((bin (expand-file-name "bin/" dir)))
        (make-directory bin)
        (dolist (name '("bwrap" "sandbox-exec"))
          (with-temp-file (expand-file-name name bin)
            (insert "#!/bin/sh\necho 'cannot make a sandbox' >&2; exit 1\n"))
          (set-file-modes (expand-file-name name bin) #o755))
        (let ((exec-path (cons bin exec-path)))
          (let ((result (eglot-trx-unzip-test--get jar "m/none" "*/none")))
            (should (eq 'error (car result)))
            (should (string-search "cannot make a sandbox" (cadr result))))))
      (eglot-trx-unzip-test--check jar)
      (should-error (eglot-trx-unzip "eglot-trx-none" jar '("x") #'ignore))
      ;; Cancelled.
      (let ((called nil) (before (length (process-list))))
        (funcall (eglot-trx-unzip "unzip" jar '("m/bomb")
                                  (lambda (&rest _) (setq called t))))
        (should (= before (length (process-list))))
        (accept-process-output nil 0.2)
        (should-not called)))))

(ert-deftest eglot-trx-unzip-test-profile ()
  "The profile allows nothing else than reading."
  (let ((eglot-trx-sandbox-profiles nil))
    (let ((profile (eglot-trx-sandbox-profile 'unzip)))
      (should (eq 'minimal (plist-get profile :base)))
      (should (equal '(libraries) (plist-get profile :read)))
      (dolist (property '(:network :write :capabilities :home :tmp :project))
        (should-not (plist-get profile property))))))

(provide 'eglot-trx-unzip-test)
;;; eglot-trx-unzip-test.el ends here
