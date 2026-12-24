;;; eglot-trx-sandbox-test.el --- Unit tests for the sandboxed parser  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of the process parsing untrusted data.  Those that confine it
;; are skipped if there is no sandbox that works here.

;;; Code:

(require 'ert)
(require 'eglot-trx-sandbox)

(defmacro eglot-trx-sandbox-test--with (backend &rest body)
  "Run BODY with BACKEND and no process running, before or after."
  (declare (indent 1) (debug t))
  `(let ((eglot-trx-sandbox-backend ,backend)
         (eglot-trx-sandbox--warned nil))
     (eglot-trx-sandbox--stop)
     (unwind-protect (progn ,@body)
       (eglot-trx-sandbox--stop))))

(defun eglot-trx-sandbox-test--wait (pred)
  "Wait until PRED holds, for at most 10s, and return its value."
  (let ((end (+ (float-time) 10)))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.01))
    (funcall pred)))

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
    (should-not (eq 'none (process-get eglot-trx-sandbox--process :backend)))))

(defun eglot-trx-sandbox-test--try (directory &rest attempts)
  "Return which ATTEMPTS succeed in the sandbox of the parser.
DIRECTORY is that of its input.  Each attempt is a form; its value is
non-nil if it succeeds without an error."
  (pcase-let ((`(,command . ,process-environment)
               (eglot-trx-sandbox--command directory)))
    ;; The usual command, but evaluating forms instead of the program.
    (setq command
          (append (butlast command 4)
                  (list "--eval"
                        (prin1-to-string
                         `(princ (list ,@(mapcar
                                          (lambda (form)
                                            `(condition-case nil
                                                 (and ,form t)
                                               (error nil)))
                                          attempts)))))))
    (with-temp-buffer
      (should (eql 0 (apply #'call-process (car command) nil '(t nil) nil
                            (cdr command))))
      (car (read-from-string (buffer-string))))))

(ert-deftest eglot-trx-sandbox-test-confinement ()
  "The process can neither read other files, nor write, nor connect."
  (skip-unless (eglot-trx-sandbox-test--works-p))
  (let* ((dir (file-truename (make-temp-file "eglot-trx-sandbox-test" t)))
         (input (expand-file-name "input" dir))
         (secret (file-truename (make-temp-file "eglot-trx-secret" nil nil "x")))
         (server (make-network-process :name "eglot-trx-test" :server t
                                       :host "127.0.0.1" :service t :noquery t))
         (connect `(make-network-process
                    :name "x" :host "127.0.0.1"
                    :service ,(process-contact server :service)))
         (listen '(make-network-process :name "x" :server t :host "127.0.0.1"
                                        :service t))
         (run `(call-process ,(eglot-trx-sandbox--emacs) nil t nil "--version")))
    (write-region "x" nil input nil 'silent)
    (unwind-protect
        (eglot-trx-sandbox-test--with 'auto
          (cl-flet ((try (&rest forms)
                      (apply #'eglot-trx-sandbox-test--try dir forms)))
            (should (equal (try `(insert-file-contents ,input)
                                `(insert-file-contents ,secret)
                                `(write-region "x" nil ,(concat dir "/x"))
                                '(progn (write-region "x" nil "/x") t)
                                run connect listen
                                '(getenv "HOME") '(getenv "PATH"))
                           '(t nil nil nil nil nil nil nil nil)))
            ;; Check the check: these can succeed.
            (let ((eglot-trx-sandbox-profiles
                   `((html-parser :read (,secret) :network full
                                  :capabilities (subprocesses)))))
              (should (equal (try `(insert-file-contents ,secret) run connect
                                  listen)
                             '(t t t t))))
            (when (eq (eglot-trx-sandbox--backend) 'bwrap)
              (let ((eglot-trx-sandbox-profiles
                     '((html-parser :network loopback))))
                (should (equal (try connect listen) '(nil t))))
              (should (equal (try '(file-exists-p "/usr/bin")
                                  `(file-exists-p ,secret)
                                  '(progn (write-region "x" nil "/dev/shm/x") t))
                             '(nil nil nil)))
              ;; The filter of system calls alone blocks the network.
              (when (eglot-trx-seccomp-architecture)
                (let ((eglot-trx-sandbox-profiles
                       '((html-parser :bwrap (:options ("--share-net"))))))
                  (should (equal (try connect listen) '(nil nil))))))))
      (delete-process server)
      (delete-file secret)
      (delete-directory dir t))))

(ert-deftest eglot-trx-sandbox-test-backend ()
  "`auto' depends on the system; a missing program is an error."
  (eglot-trx-sandbox-test--with 'auto
    (let ((warnings 0))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (&rest _) (cl-incf warnings))))
        (let ((system-type 'gnu/linux))
          (should (eq (eglot-trx-sandbox--backend) 'bwrap)))
        (let ((system-type 'darwin))
          (should (eq (eglot-trx-sandbox--backend) 'sandbox-exec)))
        (should (= warnings 0))
        (let ((system-type 'windows-nt))
          (should (eq (eglot-trx-sandbox--backend) 'none))
          (should (eq (eglot-trx-sandbox--backend) 'none)))
        (should (= warnings 1))
        (let ((system-type 'berkeley-unix))
          (should-error (eglot-trx-sandbox--backend))))))
  (eglot-trx-sandbox-test--with 'bwrap
    (let ((exec-path nil))
      (pcase-let ((`(,status ,message) (eglot-trx-sandbox-test--parse "x")))
        (should (eq status 'error))
        (should (string-search "install bubblewrap" message))
        (should (string-search "eglot-trx-sandbox-backend" message)))
      (should-not eglot-trx-sandbox--process))))

(ert-deftest eglot-trx-sandbox-test-queue ()
  "Requests are answered in order; those not sent can be withdrawn."
  (eglot-trx-sandbox-test--with 'none
    (let (log)
      (cl-flet ((ask (name)
                  (eglot-trx-sandbox-parse-html
                   name (lambda (_ _) (push name log)))))
        (ask "a")
        (let ((withdraw (ask "b")))
          (ask "c")
          (funcall withdraw))
        (eglot-trx-sandbox-test--wait (lambda () (member "c" log)))
        (should (equal log '("c" "a")))))))

(ert-deftest eglot-trx-sandbox-test-replaced ()
  "The process is reused, then replaced, and its directory deleted."
  (eglot-trx-sandbox-test--with 'none
    (eglot-trx-sandbox-test--parse "x")
    (let* ((first eglot-trx-sandbox--process)
           (dir (process-get first :directory)))
      (should (file-directory-p dir))
      (eglot-trx-sandbox-test--parse "x")
      (should (eq first eglot-trx-sandbox--process))
      (process-put first :requests eglot-trx-sandbox--max-requests)
      (should (eq 'ok (car (eglot-trx-sandbox-test--parse "x"))))
      (should-not (eq first eglot-trx-sandbox--process))
      (should-not (process-live-p first))
      (should-not (file-exists-p dir)))
    ;; When idle, it is stopped.
    (let ((eglot-trx-sandbox-idle-timeout 0.05))
      (eglot-trx-sandbox-test--parse "x")
      (should (eglot-trx-sandbox-test--wait
               (lambda () (null eglot-trx-sandbox--process)))))))

(ert-deftest eglot-trx-sandbox-test-failures ()
  "A process that dies, hangs or misbehaves is an error, then replaced."
  (skip-unless (executable-find "sh"))
  (pcase-dolist (`(,script . ,expected)
                 ;; They read first: writing to a process that is gone
                 ;; ends Emacs in batch mode, by SIGPIPE.
                 '(("read x; echo oops >&2; exit 3" . "ended: oops")
                   ("read x; exit 3" . "ended")
                   ("sleep 60" . "took more than")
                   ("read x; echo 'not json'; sleep 60" . "malformed answer")
                   ("read x; echo '[1,\"p\",0]'; sleep 60" . "Malformed answer")
                   ("read x; echo '{\"error\":\"why\"}'; sleep 60" . "why")
                   ("read x; yes; sleep 60" . "too large")))
    (eglot-trx-sandbox-test--with 'none
      (let ((eglot-trx-sandbox-timeout 1))
        (cl-letf (((symbol-function 'eglot-trx-sandbox--command)
                   (lambda (&rest _)
                     (cons (list "sh" "-c" script) process-environment)))
                  ((default-value 'eglot-trx-sandbox--max-answer) 100000))
          (pcase-let ((`(,status ,message) (eglot-trx-sandbox-test--parse "x")))
            (should (eq status 'error))
            (should (string-search expected message)))))
      (eglot-trx-sandbox--stop)
      (should (eq 'ok (car (eglot-trx-sandbox-test--parse "x")))))))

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
