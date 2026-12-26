;;; eglot-trx-sandbox-helpers.el --- Helpers for tests of sandboxed processes  -*- lexical-binding: t; -*-

;;; Commentary:

;; Shared by the tests of the sandboxed parser, of downloads and of
;; unzip.  Not a file of tests itself, so that requiring it does not
;; load tests twice.

;;; Code:

(defun eglot-trx-sandbox-test--wait (pred)
  "Wait until PRED holds, for at most 10s, and return its value."
  (let ((end (+ (float-time) 10)))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.01))
    (funcall pred)))

(defun eglot-trx-sandbox-test--works-p ()
  "Return non-nil if there is a sandbox that works here."
  (pcase system-type
    ('gnu/linux
     (and (executable-find "bwrap")
          (eql 0 (call-process "bwrap" nil nil nil "--unshare-all"
                               "--ro-bind" "/" "/" "true"))))
    ('darwin
     (and (executable-find "sandbox-exec")
          (eql 0 (call-process "sandbox-exec" nil nil nil
                               "-p" "(version 1)(allow default)" "true"))))))

(provide 'eglot-trx-sandbox-helpers)
;;; eglot-trx-sandbox-helpers.el ends here
