;;; eglot-trx-ignores-integration.el --- Integration tests of the ignores  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the `ignores' and `rust-analyzer/ignores' extensions, with
;; `eglot-trx-ignores-mode', against a real rust-analyzer in --batch,
;; on a copy of test/fixtures/rust-project with a target/ directory.
;; Checks the directories Eglot watches, before and after new
;; directories are created, and the settings rust-analyzer is sent.
;; Skipped when rust-analyzer or cargo is not installed.
;;
;; Run with "make test-integration".

;;; Code:

(require 'ert)
(require 'eglot)
(require 'filenotify)
(require 'eglot-trx)
(require 'eglot-trx-ignores)
(require 'eglot-trx-rust-analyzer)

(defconst eglot-trx-ign-itest--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the fixture projects.")

(define-derived-mode eglot-trx-ign-itest-mode prog-mode "Rust"
  "Stand-in for a Rust major mode, when rust-ts-mode is unusable.")

(defun eglot-trx-ign-itest--wait (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.05)
      ;; File notification events arrive as input events, which only
      ;; `read-event' gets in --batch.
      (let ((ev (read-event nil nil 0.01)))
        (when (eq (car-safe ev) 'file-notify)
          (file-notify-handle-event ev))))
    (funcall pred)))

(defun eglot-trx-ign-itest--watched (server dir)
  "Return the directories SERVER watches, relative to DIR, sorted."
  (let (dirs)
    (maphash (lambda (_id descs)
               (dolist (d descs)
                 (when-let* ((w (and d (gethash d file-notify-descriptors))))
                   (push (file-name-as-directory (file-relative-name
                          (file-notify--watch-directory w) dir))
                         dirs))))
             (eglot--file-watches server))
    (sort (delete-dups dirs) #'string<)))

(ert-deftest eglot-trx-ign-itest-rust-analyzer ()
  (let* ((ra (or (getenv "EGLOT_TRX_RUST_ANALYZER")
                 (executable-find "rust-analyzer")
                 (ert-skip "rust-analyzer not found")))
         (_ (or (executable-find "cargo") (ert-skip "cargo not found")))
         (mode (if (and (require 'rust-ts-mode nil t) (treesit-ready-p 'rust t))
                   'rust-ts-mode
                 'eglot-trx-ign-itest-mode))
         (dir (file-name-as-directory
               (file-truename (make-temp-file "eglot-trx-ign-itest" t))))
         (eglot-server-programs `((,mode ,ra)))
         (eglot-autoshutdown nil)
         (eglot-trx-extensions nil)
         (project-vc-extra-root-markers '("Cargo.toml"))
         (eglot-trx-ignores-rules '(("Cargo.toml" "./skipped.rs/")))
         (eglot-trx-ignores--cache (make-hash-table :test #'equal))
         (was-on eglot-trx-mode)
         (was-ignores eglot-trx-ignores-mode))
    (copy-directory (expand-file-name "rust-project" eglot-trx-ign-itest--fixtures)
                    dir nil nil t)
    (make-directory (expand-file-name "target/debug/deps" dir) t)
    (with-temp-file (expand-file-name "target/debug/deps/x.rs" dir))
    (eglot-trx-ignores-mode 1)
    (eglot-trx-enable mode 'ignores 'rust-analyzer/ignores
                      'rust-analyzer/server-status)
    (unwind-protect
        (with-current-buffer (find-file-noselect
                              (expand-file-name "src/lib.rs" dir))
          (funcall mode)
          (apply #'eglot (eglot--guess-contact))
          (should (eglot-trx-ign-itest--wait #'eglot-managed-p 30))
          (let ((server (eglot-current-server)))
            ;; Settings.
            (should (equal (plist-get
                            (plist-get
                             (plist-get (eglot--workspace-configuration-plist
                                         server)
                                        :rust-analyzer)
                             :files)
                            :excludeDirs)
                           ["target" "skipped.rs"]))
            ;; rust-analyzer registers its watchers once it has loaded
            ;; the workspace.
            (should (eglot-trx-ign-itest--wait
                     (lambda () (member "src/" (eglot-trx-ign-itest--watched
                                                server dir)))
                     120))
            (should-not (cl-some (lambda (d) (string-prefix-p "target" d))
                                 (eglot-trx-ign-itest--watched server dir)))
            ;; Eglot watches a directory created later if its name
            ;; matches one of the server's globs (**/*.rs here), unless
            ;; it is ignored.
            (make-directory (expand-file-name "src/kept.rs" dir))
            (make-directory (expand-file-name "skipped.rs" dir))
            (should (eglot-trx-ign-itest--wait
                     (lambda () (member "src/kept.rs/"
                                        (eglot-trx-ign-itest--watched
                                         server dir)))
                     10))
            (should-not (member "skipped.rs/"
                                (eglot-trx-ign-itest--watched server dir)))
            (should-not (cl-some (lambda (d) (string-prefix-p "target" d))
                                 (eglot-trx-ign-itest--watched server dir)))))
      (dolist (b (buffer-list))
        (when-let* ((f (buffer-file-name b)))
          (when (string-prefix-p dir (file-truename f))
            (with-current-buffer b
              (when-let* ((s (eglot-current-server)))
                (ignore-errors (eglot-shutdown s nil 5)))
              (set-buffer-modified-p nil))
            (kill-buffer b))))
      (eglot-trx-mode (if was-on 1 -1))
      (eglot-trx-ignores-mode (if was-ignores 1 -1))
      (delete-directory dir t))))

(provide 'eglot-trx-ignores-integration)
;;; eglot-trx-ignores-integration.el ends here
