;;; eglot-trx-sandbox-on.el --- Run tests with sandboxed servers  -*- lexical-binding: t; -*-

;;; Commentary:

;; Not a test: loaded before integration tests, it makes them run their
;; language servers in the sandbox.  See `make
;; test-integration-sandbox'.

;;; Code:

(require 'eglot-trx-sandbox-eglot)

(setq eglot-trx-sandbox-home-directory
      (file-name-as-directory (make-temp-file "eglot-trx-homes" t)))
(add-hook 'kill-emacs-hook
          (lambda ()
            ;; Go makes its caches read-only.
            (call-process "chmod" nil nil nil "-R" "u+w"
                          eglot-trx-sandbox-home-directory)
            (delete-directory eglot-trx-sandbox-home-directory t)))
;; The copy of this fixture is not under version control, and Eglot would
;; take src/ for the project.
(setq project-vc-extra-root-markers '("Cargo.toml"))
;; Passing tests would mean nothing if a server were not confined.
(add-hook 'eglot-server-initialized-hook
          (lambda (server)
            (unless (eglot-trx--command-sandbox
                     (process-command (jsonrpc--process server)))
              (message "Not in a sandbox: %S" server)
              (kill-emacs 99))))
(advice-add 'make-process :before
            (lambda (&rest args)
              (when (and (member (plist-get args :name)
                                 '("eglot-trx-go-doc" "eglot-trx-stratalsp"))
                         (not (eglot-trx--command-sandbox
                               (plist-get args :command))))
                (message "Not in a sandbox: %S" args)
                (kill-emacs 99))))
(eglot-trx-sandbox-mode 1)

(provide 'eglot-trx-sandbox-on)
;;; eglot-trx-sandbox-on.el ends here
