;;; eglot-trx-stratalsp-integration.el --- Integration tests against stratalsp  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the stratalsp extensions against a real stratalsp in --batch,
;; on a copy of test/fixtures/strata-project.  stratalsp is looked up
;; in $EGLOT_TRX_STRATALSP, then PATH; tests are skipped when it is
;; not installed.  The buffers use a mode defined here, so Strata's
;; core-st-mode is not needed.
;;
;; Run with "make test-integration".

;;; Code:

(require 'ert)
(require 'eglot)
(require 'eglot-trx)
(require 'eglot-trx-stratalsp)

(defconst eglot-trx-stratalsp-itest--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the fixture projects.")

(define-derived-mode eglot-trx-stratalsp-itest-mode prog-mode "Core-Test"
  "Stand-in for Strata's core-st-mode.")

(defun eglot-trx-stratalsp-itest--wait (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (funcall pred)))

(defun eglot-trx-stratalsp-itest--ready (buffer)
  "Wait until the dump of BUFFER is ready; return BUFFER."
  (should (eglot-trx-stratalsp-itest--wait
           (lambda ()
             (not (buffer-local-value 'eglot-trx-stratalsp--process buffer)))
           30))
  buffer)

(defmacro eglot-trx-stratalsp-itest--with-project (dir &rest body)
  "Run BODY with DIR bound to a copy of the fixture, stratalsp managing it.
BODY runs in the example.core.st buffer.  Afterwards shut down
servers, kill buffers in the copy and delete it."
  (declare (indent 1) (debug t))
  `(let* ((stratalsp (or (getenv "EGLOT_TRX_STRATALSP")
                         (executable-find "stratalsp")
                         (ert-skip "stratalsp not found")))
          (,dir (file-name-as-directory
                 (file-truename
                  (make-temp-file "eglot-trx-stratalsp-itest" t))))
          (project-vc-extra-root-markers '("example.core.st"))
          (eglot-server-programs
           `((eglot-trx-stratalsp-itest-mode ,stratalsp)))
          (eglot-autoshutdown nil)
          (eglot-trx-extensions nil)
          (was-on eglot-trx-mode))
     (copy-directory (expand-file-name "strata-project"
                                       eglot-trx-stratalsp-itest--fixtures)
                     ,dir nil nil t)
     (eglot-trx-enable 'eglot-trx-stratalsp-itest-mode
                       'stratalsp/heap-api 'stratalsp/debug)
     (unwind-protect
         (with-current-buffer (find-file-noselect
                               (expand-file-name "example.core.st" ,dir))
           (eglot-trx-stratalsp-itest-mode)
           (apply #'eglot (eglot--guess-contact))
           (should (eglot-trx-stratalsp-itest--wait #'eglot-managed-p 30))
           ,@body)
       (dolist (b (buffer-list))
         (when-let* ((f (buffer-file-name b)))
           (when (string-prefix-p ,dir (file-truename f))
             (with-current-buffer b
               (when-let* ((s (eglot-current-server)))
                 (ignore-errors (eglot-shutdown s nil 5)))
               (set-buffer-modified-p nil))
             (kill-buffer b))))
       (dolist (b (buffer-list))
         (when (string-prefix-p "*stratalsp " (buffer-name b))
           (kill-buffer b)))
       (eglot-trx-mode (if was-on 1 -1))
       (delete-directory ,dir t))))

(ert-deftest eglot-trx-stratalsp-itest-activation ()
  (let ((eglot-trx-stratalsp-heap-api t))
    (eglot-trx-stratalsp-itest--with-project _dir
      (should (equal (eglot-trx-server-name (eglot-current-server))
                     "stratalsp"))
      (should (equal (sort (copy-sequence eglot-trx--active))
                     '(stratalsp/debug stratalsp/heap-api)))
      (should (eq (plist-get (eglot-initialization-options
                              (eglot-current-server))
                             :heapApi)
                  t)))))

(ert-deftest eglot-trx-stratalsp-itest-heap-api-auto ()
  (let ((eglot-trx-stratalsp-heap-api 'auto))
    (eglot-trx-stratalsp-itest--with-project _dir
      ;; Nothing to send: Eglot's empty object.
      (let ((opts (eglot-initialization-options (eglot-current-server))))
        (should-not (and (consp opts) (plist-member opts :heapApi))))
      (let ((eglot-trx-stratalsp-heap-api nil))
        (should (eq (plist-get (eglot-initialization-options
                                (eglot-current-server))
                               :heapApi)
                    :json-false))))))

(ert-deftest eglot-trx-stratalsp-itest-dump ()
  (eglot-trx-stratalsp-itest--with-project _dir
    (let ((source (current-buffer)))
      (goto-char (point-min))
      (search-forward "int.ge(area")
      (backward-char 2)
      (let* ((buf (eglot-trx-stratalsp-itest--ready
                   (eglot-trx-stratalsp-dump)))
             (line (line-number-at-pos)))
        (with-current-buffer buf
          (should (derived-mode-p 'eglot-trx-stratalsp-dump-mode))
          (should (string-match-p "^== symbols" (buffer-string)))
          ;; Point is on the symbol at point in the source.
          (should (looking-at (format "%d:[0-9]+ area " line)))
          ;; Its definition is a button to the source.
          (should (re-search-forward "-> \\([0-9]+\\):" (line-end-position)))
          (let ((def-line (string-to-number (match-string 1))))
            (push-button (match-beginning 1))
            (should (eq (current-buffer) source))
            (should (= (line-number-at-pos) def-line))
            (should (looking-at "area("))))))
    ;; Unsaved changes are analyzed, and `g' runs the dump again.
    (goto-char (point-max))
    (insert "\nfoo bar;\n")
    (let ((line (line-number-at-pos)))
      (with-current-buffer (eglot-trx-stratalsp-itest--ready
                            (eglot-trx-stratalsp-dump))
        (should (string-match-p (format "^== diagnostics (1)\n%d:1: " (1- line))
                                (buffer-string)))
        (let ((inhibit-read-only t)) (erase-buffer))
        (revert-buffer)
        (eglot-trx-stratalsp-itest--ready (current-buffer))
        (should (string-match-p "^== diagnostics (1)\n" (buffer-string)))))))

(ert-deftest eglot-trx-stratalsp-itest-dump-trees ()
  (eglot-trx-stratalsp-itest--with-project _dir
    (goto-char (point-min))
    (search-forward "type Key")
    (backward-char 1)
    (with-current-buffer (eglot-trx-stratalsp-itest--ready
                          (eglot-trx-stratalsp-dump-trees))
      (should (string-match-p "op Core.command_typedecl" (buffer-string)))
      ;; The last node starting before point: the name Key, on line 3.
      (should (looking-at " *3:6 ident Key"))
      (should (button-at (+ (point) (current-indentation)))))))

(provide 'eglot-trx-stratalsp-integration)
;;; eglot-trx-stratalsp-integration.el ends here
