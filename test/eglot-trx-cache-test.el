;;; eglot-trx-cache-test.el --- Tests of the caches  -*- lexical-binding: t; -*-

;;; Commentary:

;; The same tests run against each cache backend.  The sqlite tests are
;; skipped if Emacs has no SQLite support.

;;; Code:

(require 'ert)
(require 'eglot-trx-cache)

(defmacro eglot-trx-cache-test--with-sqlite (var file &rest body)
  "Run BODY with VAR an sqlite cache in a new database, FILE its path."
  (declare (indent 2) (debug t))
  `(progn
     (unless (sqlite-available-p) (ert-skip "No SQLite support"))
     (let* ((dir (make-temp-file "eglot-trx-cache" t))
            (,file (expand-file-name "sub/cache.sqlite" dir))
            (,var (eglot-trx-cache-sqlite-create ,file)))
       (unwind-protect (progn ,@body)
         (eglot-trx-cache-close ,var)
         (delete-directory dir t)))))

(defun eglot-trx-cache-test--basics (cache)
  "Check the behavior shared by all backends on the empty CACHE."
  (should-not (eglot-trx-cache-get cache "a"))
  (eglot-trx-cache-put cache "a" "body" 60)
  (should (equal (eglot-trx-cache-get cache "a") "body"))
  ;; Structured values come back equal.
  (let ((value '(error . "HTTP 404\nmore")))
    (eglot-trx-cache-put cache "b" value 60)
    (should (equal (eglot-trx-cache-get cache "b") value)))
  (let ((text "naïve ✓ \"quoted\" \\ #(x)"))
    (eglot-trx-cache-put cache "c" text 60)
    (should (equal (eglot-trx-cache-get cache "c") text)))
  ;; Replacing.
  (eglot-trx-cache-put cache "a" "new" 60)
  (should (equal (eglot-trx-cache-get cache "a") "new"))
  ;; Removing.
  (eglot-trx-cache-remove cache "a")
  (should-not (eglot-trx-cache-get cache "a"))
  (eglot-trx-cache-remove cache "never")
  ;; Clearing.
  (eglot-trx-cache-clear cache)
  (should-not (eglot-trx-cache-get cache "b"))
  (should-not (eglot-trx-cache-get cache "c")))

(defun eglot-trx-cache-test--expiration (cache count)
  "Check expiration on the empty CACHE.
COUNT returns the number of entries stored, expired or not."
  (let ((now 1000.0))
    (cl-letf (((symbol-function 'float-time)
               (lambda (&optional _) now)))
      (eglot-trx-cache-put cache "short" "s" 10)
      (eglot-trx-cache-put cache "long" "l" 100)
      (setq now 1009.0)
      (should (equal (eglot-trx-cache-get cache "short") "s"))
      (setq now 1010.0)
      (should-not (eglot-trx-cache-get cache "short"))
      (should (equal (eglot-trx-cache-get cache "long") "l"))
      (setq now 1050.0)
      (eglot-trx-cache-purge cache)
      (should (= 1 (funcall count)))
      ;; Storing purges, once per purge interval.
      (let ((eglot-trx-cache-purge-interval 30))
        (setq now 1200.0)
        (eglot-trx-cache-put cache "x" "x" 10)
        (should (= 1 (funcall count)))
        (eglot-trx-cache-put cache "y" "y" 10)
        (setq now 1215.0)
        (eglot-trx-cache-put cache "z" "z" 100)
        ;; Less than 30s since the last purge: x and y stay stored.
        (should (= 3 (funcall count)))
        (should-not (eglot-trx-cache-get cache "x"))
        (setq now 1231.0)
        (eglot-trx-cache-put cache "w" "w" 100)
        (should (= 2 (funcall count)))))))

(ert-deftest eglot-trx-cache-test-memory ()
  "The in-memory backend."
  (let ((cache (eglot-trx-cache-memory-create)))
    (eglot-trx-cache-test--basics cache)
    (eglot-trx-cache-test--expiration
     cache (lambda () (hash-table-count (eglot-trx-cache-memory-table cache))))))

(defun eglot-trx-cache-test--sqlite-count (cache)
  "Return the number of rows of the sqlite CACHE."
  (caar (sqlite-select (eglot-trx-cache-sqlite-db cache)
                       "SELECT count(*) FROM entries")))

(ert-deftest eglot-trx-cache-test-sqlite ()
  "The sqlite backend."
  (eglot-trx-cache-test--with-sqlite cache _file
    (eglot-trx-cache-test--basics cache)
    (eglot-trx-cache-test--expiration
     cache (lambda () (eglot-trx-cache-test--sqlite-count cache)))))

(ert-deftest eglot-trx-cache-test-sqlite-persistence ()
  "Entries survive reopening the database, expired ones are purged."
  (eglot-trx-cache-test--with-sqlite cache file
    (eglot-trx-cache-put cache "kept" '(ok . "body") 3600)
    (eglot-trx-cache-put cache "gone" "x" -1)
    (should (= 2 (eglot-trx-cache-test--sqlite-count cache)))
    (eglot-trx-cache-close cache)
    (let ((again (eglot-trx-cache-sqlite-create file)))
      (unwind-protect
          (progn
            (should (equal (eglot-trx-cache-get again "kept") '(ok . "body")))
            ;; Opening purged the expired entry.
            (should (= 1 (eglot-trx-cache-test--sqlite-count again))))
        (eglot-trx-cache-close again)))))

(ert-deftest eglot-trx-cache-test-create ()
  "Choosing the backend, with fallback to memory."
  (should (eglot-trx-cache-memory-p (eglot-trx-cache-create 'memory "/x")))
  (let ((inhibit-message t))
    (if (sqlite-available-p)
        (let* ((dir (make-temp-file "eglot-trx-cache" t))
               (cache (eglot-trx-cache-create
                       'auto (expand-file-name "c.sqlite" dir))))
          (unwind-protect
              (should (eglot-trx-cache-sqlite-p cache))
            (eglot-trx-cache-close cache)
            (delete-directory dir t))
          ;; A file that cannot be created.
          (should (eglot-trx-cache-memory-p
                   (eglot-trx-cache-create 'sqlite "/proc/no/such/c.sqlite"))))
      (should (eglot-trx-cache-memory-p (eglot-trx-cache-create 'auto "/x"))))))

(provide 'eglot-trx-cache-test)
;;; eglot-trx-cache-test.el ends here
