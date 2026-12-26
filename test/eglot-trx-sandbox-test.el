;;; eglot-trx-sandbox-test.el --- Unit tests for the sandboxed parser  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of the process parsing untrusted data.  Those that confine it
;; are skipped if there is no sandbox that works here.  How such
;; processes are managed and confined is tested by quicksand.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'eglot-trx-sandbox)
(require 'eglot-trx-sandbox-helpers)

(defmacro eglot-trx-sandbox-test--with (backend &rest body)
  "Run BODY with BACKEND and no process running, before or after."
  (declare (indent 1) (debug t))
  `(let ((quicksand-backend ,backend)
         (quicksand--warned nil))
     (quicksand-stop-worker eglot-trx-sandbox--parser)
     (unwind-protect (progn ,@body)
       (quicksand-stop-worker eglot-trx-sandbox--parser))))

(defun eglot-trx-sandbox-test--parse (html)
  "Return (STATUS VALUE) for the string HTML."
  (let (result)
    (eglot-trx-sandbox-parse-html html (lambda (&rest args) (setq result args)))
    (eglot-trx-sandbox-test--wait (lambda () result))))

(defun eglot-trx-sandbox-test--libxml (html)
  "Return the DOM of the string HTML, parsed in this Emacs."
  (with-temp-buffer
    (insert html)
    (libxml-parse-html-region (point-min) (point-max))))

(defun eglot-trx-sandbox-test--check-parsing ()
  "Check that parsing in the process gives the DOM that libxml does."
  (dolist (html (list "" "text" "<br>"
                      "<p id=a class='b c'>h&eacute;llo → <b>w\n</b><!-- x --></p>"
                      "<a href>x</a><p>\"\\\t</p>"
                      ;; Deeper than JSON can be nested.
                      (concat (apply #'concat (make-list 60 "<div>")) "deep")
                      ;; Larger than a pipe's buffer.
                      (apply #'concat (make-list 20000 "<p>paragraph</p>"))))
    (should (equal (eglot-trx-sandbox-test--parse html)
                   (list 'ok (eglot-trx-sandbox-test--libxml html)))))
  ;; Bytes that are not UTF-8.
  (should (equal (eglot-trx-sandbox-test--parse "<p>a\x3fffffz</p>")
                 '(ok (html nil (body nil (p nil "a\N{REPLACEMENT CHARACTER}z")))))))

(ert-deftest eglot-trx-sandbox-test-unconfined ()
  "Parsing in an unconfined process."
  (eglot-trx-sandbox-test--with 'none
    (eglot-trx-sandbox-test--check-parsing)))

(ert-deftest eglot-trx-sandbox-test-confined ()
  "Parsing in a confined process."
  (skip-unless (eglot-trx-sandbox-test--works-p))
  (eglot-trx-sandbox-test--with 'auto
    (eglot-trx-sandbox-test--check-parsing)
    (should-not (eq 'none (process-get (quicksand--worker-process
                                        eglot-trx-sandbox--parser)
                                       :backend)))))

(ert-deftest eglot-trx-sandbox-test-profile ()
  "The parser is confined as quicksand's sandboxed Emacs is, or as told."
  (let ((quicksand-profiles nil))
    (should (equal (plist-get (quicksand-profile 'eglot-trx-html-parser) :read)
                   (plist-get (quicksand-profile 'emacs) :read)))
    (should-not (plist-get (quicksand-profile 'eglot-trx-html-parser) :network))
    (should-not (plist-get (quicksand-profile 'eglot-trx-html-parser) :capabilities)))
  (let ((quicksand-profiles '((eglot-trx-html-parser :read ("/x")))))
    (should (member "/x" (plist-get (quicksand-profile 'eglot-trx-html-parser) :read)))))

(ert-deftest eglot-trx-sandbox-test-errors ()
  "Failures of the process are errors."
  (skip-unless (executable-find "sh"))
  (eglot-trx-sandbox-test--with 'bwrap
    (let ((exec-path nil))
      (pcase-let ((`(,status ,message) (eglot-trx-sandbox-test--parse "x")))
        (should (eq status 'error))
        (should (string-search "install bubblewrap" message)))))
  (eglot-trx-sandbox-test--with 'none
    (cl-letf (((symbol-function 'quicksand--worker-command)
               (lambda (&rest _)
                 (cons (list "sh" "-c" "read x; echo '[\"ok\",[1,\"p\",0]]'; sleep 60")
                       process-environment))))
      (should (equal (eglot-trx-sandbox-test--parse "x")
                     '(error "Malformed answer of the sandboxed parser"))))))

(ert-deftest eglot-trx-sandbox-test-decode-dom ()
  "Representations of DOMs that are not well-formed are errors."
  (should (equal (eglot-trx-sandbox--decode-dom
                  [2 "p" 1 "id" "x" "text" 1 "b" 0 "bold"])
                 '(p ((id . "x")) "text" (b nil "bold"))))
  (should-not (eglot-trx-sandbox--decode-dom []))
  (dolist (bad '([1 "p" 0] [0 "p" 1 "id" 3] ["a" "b"] [:null] [-1 "p" 0]
                 [0 "p" 0 "x"] [0 1 0] nil 3 "text" (:a 1)))
    (should-error (eglot-trx-sandbox--decode-dom bad))))

(provide 'eglot-trx-sandbox-test)
;;; eglot-trx-sandbox-test.el ends here
