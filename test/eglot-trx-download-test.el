;;; eglot-trx-download-test.el --- Unit tests for downloading  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of downloading with the real curl from a server in this Emacs, and
;; of the relay.  Nothing here needs the Internet.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'eglot-trx-download)
(require 'eglot-trx-sandbox-test)

;;;; The policy

(ert-deftest eglot-trx-download-test-parse ()
  "Only plain URLs are understood."
  (pcase-dolist (`(,url . ,endpoint)
                 '(("https://docs.rs" "https" "docs.rs" 443)
                   ("HTTPS://Docs.RS/a?b" "https" "docs.rs" 443)
                   ("https://a.b?x" "https" "a.b" 443)
                   ("http://localhost:8080/x" "http" "localhost" 8080)
                   ("http://a/" "http" "a" 80)
                   ("https://user@a/") ("https://u:p@a/") ("https://a\\@b/")
                   ("https://a#@b/") ("https://[::1]/") ("https://a:b/")
                   ("https://a:/") ("https://a b/") ("https://a/\n") ("https:///x")
                   ("https:/a/") ("//a/") ("file:///etc/passwd") ("ftp://a/")
                   ("https://a/\"") ("https://\u00e9.fr/") ("https://-a/") ("")
                   (" https://a/") ("https://a;b/")))
    (ert-info (url)
      (should (equal endpoint (eglot-trx-download--parse url)))))
  (should-not (eglot-trx-download--parse
               (concat "https://a/" (make-string 9000 ?a)))))

(ert-deftest eglot-trx-download-test-policy ()
  "The policy allows public hosts by HTTPS, and what the user says."
  (let ((eglot-trx-download-local-hosts '("LocalHost:8080" "intranet"))
        (public [1 1 1 1 443]) (private [10 0 0 1 443]))
    (pcase-dolist
        (`(,allowed ,endpoint . ,rest)
         `((t ("https" "a" 443)) (nil nil)
           (nil ("http" "a" 80)) (nil ("https" "a" 8443)) (nil ("http" "a" 443))
           (nil ("https" "127.0.0.1" 443)) (nil ("https" "1" 443))
           (nil ("https" "a.0x7f" 443)) (nil ("https" "1.1.1.1." 443))
           (t ("https" "a" 443) :address ,public)
           (nil ("https" "a" 443) :address ,private)
           (nil ("https" "a" 443) :address unknown)
           ;; Listed.
           (t ("http" "localhost" 8080) :address [127 0 0 1 8080])
           (nil ("http" "localhost" 22)) (nil ("https" "localhost" 443)
                                              :address [127 0 0 1 443])
           (t ("http" "intranet" 80) :address ,private)
           (t ("https" "intranet" 8443) :address ,private)
           (nil ("https" "sub.intranet" 443) :address ,private)
           ;; Redirects.
           (t ("https" "a" 443) :origin ("https" "a" 443))
           (nil ("https" "b" 443) :origin ("https" "a" 443))
           (t ("https" "b" 443) :origin ("https" "a" 443) :others ("B"))
           (nil ("http" "b" 80) :origin ("https" "a" 443) :others ("b"))
           (nil ("http" "a" 80) :origin ("https" "a" 443))
           (nil ("http" "localhost" 8080) :origin ("https" "a" 443))
           (nil ("http" "intranet" 22) :origin ("http" "intranet" 80))))
      (ert-info ((format "%S %S" endpoint rest))
        (should (eq allowed (not (apply #'eglot-trx-download--refusal
                                        endpoint rest))))))))

(ert-deftest eglot-trx-download-test-private ()
  "Addresses that are not of the public Internet are known."
  (dolist (address '([127 0 0 1 1] [10 1 2 3 1] [172 16 0 1 1] [172 31 0 1 1]
                     [192 168 1 1 1] [169 254 169 254 1] [100 64 0 1 1]
                     [0 0 0 0 1] [224 0 0 1 1] [255 255 255 255 1] [198 18 0 1 1]
                     [0 0 0 0 0 0 0 0 1] [0 0 0 0 0 0 0 1 1]
                     [0 0 0 0 0 #xffff #x7f00 1 1] [0 0 0 0 0 #xffff #xc0a8 1 1]
                     [0 0 0 0 1 #xffff #x0101 1 1]
                     [#x64 #xff9b 0 0 0 0 #x0a00 1 1] [#x2002 #x7f00 1 0 0 0 0 0 1]
                     [#xfe80 0 0 0 0 0 0 1 1] [#xfd00 0 0 0 0 0 0 1 1]
                     [#xff02 0 0 0 0 0 0 1 1] nil "/socket" [1 2]))
    (ert-info ((format "%S" address))
      (should (eglot-trx-download--private-p address))))
  (dolist (address '([1 1 1 1 1] [172 32 0 1 1] [100 128 0 1 1] [192 0 1 1 1]
                     [#x2606 #x4700 0 0 0 0 0 1 1]
                     [0 0 0 0 0 #xffff #x0101 #x0101 1]
                     [#x2002 #x0101 #x0101 0 0 0 0 0 1]))
    (ert-info ((format "%S" address))
      (should-not (eglot-trx-download--private-p address)))))

(ert-deftest eglot-trx-download-test-config ()
  "URLs cannot add options for curl."
  (should (equal (eglot-trx-download--config "a" "x\"y\\z" "b" t "c" 3 "d" "")
                 "a = \"x\\\"y\\\\z\"\nb\nc = 3\nd = \"\"\n"))
  (should-error (eglot-trx-download--config "a" "x\ny"))
  (should-error (eglot-trx-download--config "a" "x\ry"))
  (should (equal (eglot-trx-download--normalize
                  "https://a/\"\nproxy = \\\u00e9%2f[1-2]{a}#x")
                 "https://a/%22%0Aproxy%20=%20%5C%C3%A9%2f[1-2]{a}")))

(ert-deftest eglot-trx-download-test-report ()
  "Only the last line of what curl says is its report."
  (should (equal (eglot-trx-download--parse-report
                  "eglot-trx-download:200 \nx\neglot-trx-download:301 https://b/\n")
                 '(301 . "https://b/")))
  (should (equal (eglot-trx-download--parse-report "\neglot-trx-download:200 \n")
                 '(200)))
  (dolist (errors '("" "eglot-trx-download:200 \nx" "x eglot-trx-download:200 \n"))
    (should-not (eglot-trx-download--parse-report errors))))

(ert-deftest eglot-trx-download-test-profile ()
  "The profile has no network but the relay, and writes nothing."
  (let ((eglot-trx-sandbox-profiles nil))
    (let ((profile (eglot-trx-sandbox-profile 'downloader)))
      (should (eq 'minimal (plist-get profile :base)))
      (should (eq 'relay (plist-get profile :network)))
      (dolist (property '(:write :capabilities :home :tmp :project))
        (should-not (plist-get profile property)))
      (dolist (backend '(bwrap sandbox-exec))
        (when (and (executable-find "bwrap") (eglot-trx-seccomp-architecture))
          (cl-letf (((symbol-function 'display-warning)
                     (lambda (_ message &rest _) (ert-fail message))))
            (dolist (name '(downloader unzip))
              (eglot-trx-sandbox--check-support
               name (eglot-trx-sandbox-profile name) backend))))))))

;;;; Downloading

(defun eglot-trx-download-test--serve (answer)
  "Return a new HTTP server in this Emacs.
ANSWER gets the path of a request, and returns the whole response, or
nil to give none."
  (make-network-process
   :name "eglot-trx-test server" :server t :host "127.0.0.1" :service t
   :family 'ipv4 :coding 'binary :noquery t
   :filter (lambda (process string)
             (let ((request (concat (process-get process 'request) string)))
               (process-put process 'request request)
               (when (and (string-search "\r\n\r\n" request)
                          (string-match "\\`GET \\([^ ]+\\) " request))
                 (when-let* ((response (funcall answer (match-string 1 request))))
                   (ignore-errors
                     (process-send-string process response)
                     (process-send-eof process))))))))

(defun eglot-trx-download-test--response (status headers body)
  "Return an HTTP response with STATUS, HEADERS and BODY."
  (concat "HTTP/1.1 " status "\r\nConnection: close\r\n"
          (mapconcat (lambda (header) (concat header "\r\n")) headers "")
          "\r\n" body))

(defun eglot-trx-download-test--get (url &rest args)
  "Return (STATUS DATA) for URL, downloaded with ARGS."
  (let (result)
    (apply #'eglot-trx-download url (lambda (&rest r) (setq result r)) args)
    (eglot-trx-sandbox-test--wait (lambda () result))))

(defmacro eglot-trx-download-test--with (server answer &rest body)
  "Run BODY with SERVER the URL of one that gives ANSWER, listed as local.
Then check that nothing is left behind."
  (declare (indent 2) (debug t))
  `(let* ((process (eglot-trx-download-test--serve ,answer))
          (port (process-contact process :service))
          (,server (format "http://localhost:%s" port))
          (eglot-trx-download-local-hosts (list (format "localhost:%s" port)))
          (eglot-trx-download-redirect-hosts nil)
          (before (length (process-list))))
     (ignore ,server)
     (unwind-protect
         (progn
           ,@body
           ;; The server's own connections may end later.
           (eglot-trx-sandbox-test--wait
            (lambda () (<= (length (process-list)) before)))
           (should-not eglot-trx-sandbox-run--runs)
           (should-not (cl-some (lambda (p)
                                  (string-search "download" (process-name p)))
                                (process-list)))
           (should-not (and eglot-trx-sandbox--session-directory
                            (directory-files eglot-trx-sandbox--session-directory
                                             nil "\\`r"))))
       (eglot-trx-sandbox-run-stop-all)
       (dolist (p (process-list))
         (when (string-prefix-p "eglot-trx-test" (process-name p))
           (delete-process p))))))

(defun eglot-trx-download-test--curl-p ()
  "Return non-nil if there is a curl that is new enough."
  (ignore-errors (eglot-trx-download--curl t)))

(defun eglot-trx-download-test--check ()
  "Check downloads with the current backend."
  (let* ((requests nil) (base nil)
         ;; Not all the same, to notice data in the wrong order.
         (big (mapconcat (lambda (n) (format "%09d\n" n))
                         (number-sequence 1 200000)))
         (bomb (when (executable-find "gzip")
                 (with-temp-buffer
                   (set-buffer-multibyte nil)
                   (insert (make-string 3000000 0))
                   (let ((coding-system-for-read 'binary)
                         (coding-system-for-write 'binary))
                     (call-process-region (point-min) (point-max) "gzip" t t))
                   (buffer-string)))))
    (cl-flet ((redirect (to) (eglot-trx-download-test--response
                              "302 Found" (list (concat "Location: " to)) "no")))
      (eglot-trx-download-test--with server
          (lambda (path)
            (push path requests)
            (pcase path
              ("/ok" (eglot-trx-download-test--response "200 OK" nil "\0\377\r\nx"))
              ("/big" (eglot-trx-download-test--response "200 OK" nil big))
              ("/medium" (eglot-trx-download-test--response
                          "200 OK" nil (make-string 30000 ?x)))
              ("/bomb" (eglot-trx-download-test--response
                        "200 OK" '("Content-Encoding: gzip") bomb))
              ("/relative" (redirect "ok"))
              ("/absolute" (redirect (concat base "/relative")))
              ("/loop" (redirect "/loop"))
              ("/other" (redirect "https://other.invalid/x"))
              ("/port" (redirect "http://localhost:1/x"))
              ("/file" (redirect "file:///etc/passwd"))
              ("/none" (eglot-trx-download-test--response "302 Found" nil ""))
              ("/drop" "")
              ((pred (string-prefix-p "/odd"))
               (eglot-trx-download-test--response "200 OK" nil "odd"))
              (_ (eglot-trx-download-test--response "404 Not Found" nil "gone"))))
        (setq base server)
        (cl-flet ((get (path &rest args)
                    (apply #'eglot-trx-download-test--get (concat server path) args)))
          (should (equal (get "/ok") '(ok "\0\377\r\nx")))
          (should (equal (get "/ok#fragment") '(ok "\0\377\r\nx")))
          (should (equal (get "/missing") '(error "HTTP 404")))
          (should (equal (get "/none") '(error "HTTP 302")))
          (should (eq 'error (car (get "/drop"))))
          (should (equal (get "/relative") '(ok "\0\377\r\nx")))
          (should (equal (get "/absolute") '(ok "\0\377\r\nx")))
          ;; Sizes, also once uncompressed.
          (dotimes (_ 5)
            ;; Not `equal', whose explanation would be as long.
            (let ((result (get "/big")))
              (should (eq 'ok (car result)))
              (should (= (length big) (length (cadr result))))
              (should (eq t (compare-strings big nil nil (cadr result) nil nil)))))
          ;; This one arrives at once.  Sending more to a curl that gave up
          ;; ends Emacs in batch mode, by SIGPIPE.
          (should (string-search "larger than"
                                 (cadr (get "/medium" :max-size 10000))))
          (when bomb
            (should (= 3000000 (length (cadr (get "/bomb")))))
            (should (string-search "larger than"
                                   (cadr (get "/bomb" :max-size 100000)))))
          ;; Redirects.
          (setq requests nil)
          (should (equal (get "/loop") '(error "too many redirects")))
          (should (= 6 (length requests)))
          (let ((result (get "/other")))
            (should (eq 'refused (car result)))
            (should (string-search "other.invalid" (cadr result)))
            (should (string-search "eglot-trx-download-redirect-hosts"
                                   (cadr result))))
          (dolist (path '("/port" "/file"))
            (should (eq 'refused (car (get path)))))
          ;; Characters that mean something to curl or its configuration.
          (setq requests nil)
          (should (equal (get "/odd\"\nurl = \"http://localhost:1/\\[1-3]{a,b}")
                         '(ok "odd")))
          (should (= 1 (length requests)))
          (should (string-suffix-p "[1-3]{a,b}" (car requests)))
          ;; Proxies in the environment are not used.
          (let ((process-environment
                 (append '("http_proxy=http://localhost:1" "NO_PROXY=*"
                           "ALL_PROXY=http://localhost:1")
                         process-environment)))
            (should (equal (get "/ok") '(ok "\0\377\r\nx"))))
          ;; Not listed.
          (setq requests nil)
          (let ((eglot-trx-download-local-hosts nil))
            (should (eq 'refused (car (get "/ok"))))
            (should-not requests)))))))

(ert-deftest eglot-trx-download-test-unconfined ()
  "Downloading with curl unconfined."
  (skip-unless (eglot-trx-download-test--curl-p))
  (let ((eglot-trx-sandbox-backend 'none))
    (eglot-trx-download-test--check)))

(ert-deftest eglot-trx-download-test-sandboxed ()
  "Downloading with curl in the sandbox."
  (skip-unless (and (eglot-trx-sandbox-test--works-p)
                    (eglot-trx-download-test--curl-p)))
  (let ((eglot-trx-sandbox-backend 'auto))
    (eglot-trx-download-test--check)))

(ert-deftest eglot-trx-download-test-direct ()
  "Without Unix sockets, curl connects itself."
  (skip-unless (executable-find "curl"))
  (let ((eglot-trx-sandbox-backend 'none))
    (cl-letf (((symbol-function 'eglot-trx-download--relayed-p) #'ignore))
      (eglot-trx-download-test--with server
          (lambda (_) (eglot-trx-download-test--response "200 OK" nil "x"))
        (should (equal (eglot-trx-download-test--get (concat server "/"))
                       '(ok "x")))))))

(ert-deftest eglot-trx-download-test-confinement ()
  "Whatever curl is told, it reaches nothing but the endpoint."
  (skip-unless (and (eglot-trx-sandbox-test--works-p)
                    (eglot-trx-download-test--curl-p)))
  (let ((eglot-trx-sandbox-backend 'auto) (requests 0)
        (config (symbol-function 'eglot-trx-download--curl-config))
        (secret (file-truename (make-temp-file "eglot-trx-secret"))))
    (unwind-protect
        (eglot-trx-download-test--with server
            (lambda (_) (cl-incf requests)
              (eglot-trx-download-test--response "200 OK" nil "x"))
          (cl-flet ((try (change)
                      (cl-letf (((symbol-function 'eglot-trx-download--curl-config)
                                 (lambda (&rest args)
                                   (funcall change (apply config args)))))
                        (eglot-trx-download-test--get (concat server "/")))))
            (should (equal (try #'identity) '(ok "x")))
            (setq requests 0)
            ;; No relay: there is no network.
            (should (eq 'error
                        (car (try (lambda (c)
                                    (replace-regexp-in-string "^proxy.*$" "" c))))))
            ;; Another host, an address, another port.
            (dolist (other (list "http://other.invalid/"
                                 (string-replace "localhost" "127.0.0.1" server)
                                 "http://localhost:1/"))
              (should (eq 'refused
                          (car (try (lambda (c)
                                      (replace-regexp-in-string
                                       "^url = .*$" (format "url = \"%s\"" other)
                                       c t t)))))))
            (should (= 0 requests))
            ;; Files.
            (should-not (eq 'ok
                            (car (try (lambda (c)
                                        (replace-regexp-in-string
                                         "^proto = .*$" ""
                                         (replace-regexp-in-string
                                          "^url = .*$"
                                          (format "url = \"file://%s\"" secret)
                                          c t t)))))))
            (should-not (eq 'ok
                            (car (try (lambda (c)
                                        (concat c "output = \"/tmp/eglot-trx-x\"\nfail-early\n"))))))
            (should-not (file-exists-p "/tmp/eglot-trx-x"))))
      (delete-file secret))))

(ert-deftest eglot-trx-download-test-address ()
  "Names of private addresses are refused before anything is sent."
  (skip-unless (eglot-trx-download-test--curl-p))
  (let ((eglot-trx-sandbox-backend 'none) (received nil)
        (refusal (symbol-function 'eglot-trx-download--refusal)))
    (eglot-trx-download-test--with server
        (lambda (path) (push path received) nil)
      ;; As if the name were a public one on the usual port.
      (cl-letf (((symbol-function 'eglot-trx-download--refusal)
                 (lambda (endpoint &rest args)
                   (when (plist-get args :address)
                     (let ((eglot-trx-download-local-hosts nil))
                       (apply refusal '("https" "name" 443) args))))))
        (let ((result (eglot-trx-download-test--get (concat server "/"))))
          (should (eq 'refused (car result)))
          (should (string-search "private network" (cadr result)))
          (should-not received))))))

(ert-deftest eglot-trx-download-test-unknown-host ()
  "A host without an address is an error at once, not after the timeout."
  (skip-unless (eglot-trx-download-test--curl-p))
  (let ((eglot-trx-sandbox-backend 'none) (start (float-time)) result)
    (eglot-trx-download "https://no-such-host.invalid/"
                        (lambda (&rest args) (setq result args))
                        :timeout 20)
    (with-timeout (25) (while (not result) (accept-process-output nil 0.05)))
    (should (eq 'error (car result)))
    (should (string-search "cannot connect to no-such-host.invalid"
                           (cadr result)))
    (should (< (- (float-time) start) 15))))

(ert-deftest eglot-trx-download-test-cancel ()
  "Cancelled downloads leave nothing behind, and do not call back."
  (skip-unless (eglot-trx-download-test--curl-p))
  (let ((eglot-trx-sandbox-backend 'none) (requests 0) (called nil))
    (eglot-trx-download-test--with server (lambda (_) (cl-incf requests) nil)
      (dolist (wait '(nil t))
        (setq requests 0)
        (let ((cancel (eglot-trx-download (concat server "/")
                                          (lambda (&rest _) (setq called t)))))
          (when wait
            (eglot-trx-sandbox-test--wait (lambda () (> requests 0))))
          (funcall cancel)
          (funcall cancel)
          (accept-process-output nil 0.2)
          (should-not called)))
      ;; A server that does not answer.
      (should (eq 'error (car (eglot-trx-download-test--get
                               (concat server "/") :timeout 1)))))))

(ert-deftest eglot-trx-download-test-curl ()
  "A curl that is missing or too old is an error with guidance."
  (skip-unless (executable-find "sh"))
  (let* ((eglot-trx-download-program "eglot-trx-no-curl")
         (eglot-trx-download--checked nil)
         (eglot-trx-sandbox-backend 'none)
         (dir (make-temp-file "eglot-trx-test" t))
         (program (expand-file-name "curl" dir)))
    (cl-flet ((get () (eglot-trx-download-test--get "https://name.invalid/")))
      (unwind-protect
          (progn
            (should (eq 'refused (car (get))))
            (should (string-search "install curl 7.84" (cadr (get))))
            (setq eglot-trx-download-program program)
            (pcase-dolist (`(,version ,message)
                           '(("curl 7.83.1 (x)" "is curl 7.83.1") ("wget" "is not curl")))
              (with-temp-file program
                (insert (format "#!/bin/sh\necho '%s'\n" version)))
              (set-file-modes program #o755)
              (should (string-search message (cadr (get)))))
            (should-not eglot-trx-download--checked)
            (with-temp-file program (insert "#!/bin/sh\necho 'curl 8.0'\n"))
            (should (equal program (eglot-trx-download--curl t))))
        (delete-directory dir t)))))

(ert-deftest eglot-trx-download-test-tls ()
  "Certificates are checked, and the user can add one."
  (skip-unless (and (eglot-trx-sandbox-test--works-p) (executable-find "openssl")
                    (eglot-trx-download-test--curl-p)))
  (let* ((dir (file-name-as-directory
               (file-truename (make-temp-file "eglot-trx-test" t))))
         (default-directory dir)
         (eglot-trx-sandbox-backend 'auto)
         (free (make-network-process :name "free" :server t :service t :noquery t
                                     :host "127.0.0.1" :family 'ipv4))
         (port (process-contact free :service))
         (eglot-trx-download-local-hosts '("localhost"))
         (server nil))
    (delete-process free)
    (unwind-protect
        (progn
          (skip-unless
           (eql 0 (call-process "openssl" nil nil nil "req" "-x509" "-newkey" "rsa:2048"
                                "-nodes" "-keyout" "key" "-out" "cert" "-days" "2"
                                "-subj" "/CN=localhost"
                                "-addext" "subjectAltName=DNS:localhost")))
          (setq server (make-process
                        :name "eglot-trx-test openssl" :noquery t
                        :command (list "openssl" "s_server" "-accept"
                                       (format "127.0.0.1:%s" port)
                                       "-cert" "cert" "-key" "key" "-www" "-quiet")))
          (cl-flet ((get () (eglot-trx-download-test--get
                             (format "https://localhost:%s/" port))))
            ;; Once it listens, it is not trusted.
            (let (result)
              (cl-loop repeat 50
                       do (setq result (get))
                       while (string-search "cannot connect" (cadr result))
                       do (sleep-for 0.1))
              (should (eq 'error (car result)))
              (should (string-match-p "certificate" (cadr result))))
            (let ((process-environment
                   (cons (concat "SSL_CERT_FILE=" dir "cert") process-environment)))
              (should (eq 'ok (car (get)))))))
      (when server (delete-process server))
      (delete-directory dir t))))

;;;; The relay, without curl

(defun eglot-trx-download-test--talk (relay &rest strings)
  "Send STRINGS to RELAY, and return what it answers until it is silent.
The value is (ANSWER . OPEN), OPEN being whether the connection is."
  (let* ((answer "")
         (client (make-network-process
                  :name "eglot-trx-test client" :family 'local :coding 'binary
                  :service (eglot-trx-download--relay-socket relay) :noquery t
                  :filter (lambda (_ s) (setq answer (concat answer s)))
                  :sentinel #'ignore)))
    (dolist (string strings)
      (ignore-errors (process-send-string client string))
      (accept-process-output nil 0.05))
    (cl-loop repeat 6 do (accept-process-output nil 0.05))
    (prog1 (cons answer (process-live-p client))
      (delete-process client))))

(ert-deftest eglot-trx-download-test-relay ()
  "The relay refuses all but requests for its endpoint, at once."
  (skip-unless (featurep 'make-network-process '(:family local)))
  (eglot-trx-download-test--with _server
      (lambda (path) (concat "got " path))
    (let* ((relay (eglot-trx-download--start-relay (list "http" "localhost" port)))
           (bytes (unibyte-string (ash port -8) (logand port 255)))
           (hello "\5\1\0")
           (request (concat "\5\1\0\3\11localhost" bytes))
           (get "GET /x HTTP/1.1\r\n\r\n")
           (accepted "\5\0\5\0\0\1\0\0\0\0\0\0"))
      (unwind-protect
          (cl-flet ((talk (&rest strings)
                      (setf (eglot-trx-download--relay-count relay) 0)
                      (apply #'eglot-trx-download-test--talk relay strings))
                    (refused (code) (concat "\5\0\5" (string code)
                                            "\0\1\0\0\0\0\0\0")))
            (should (= #o700 (logand #o777 (file-modes
                                            (eglot-trx-download--relay-directory
                                             relay)))))
            (should (equal (car (talk hello request get))
                           (concat accepted "got /x")))
            ;; All at once, and by bytes.
            (should (equal (car (talk (concat hello request get)))
                           (concat accepted "got /x")))
            (should (equal (car (apply #'talk (mapcar #'unibyte-string (concat hello request))))
                           accepted))
            ;; Other names and ports; addresses; other commands.
            (dolist (case `((,(concat "\5\1\0\3\5other" bytes) 2)
                            ("\5\1\0\3\11localhost\0\1" 2)
                            (,(concat "\5\1\0\3\0" bytes) 2)
                            (,(concat "\5\1\0\1\177\0\0\1" bytes) 8)
                            ("\5\1\0\1" 8)
                            (,(concat "\5\1\0\4" (make-string 16 0) bytes) 8)
                            (,(concat "\5\2\0\3\11localhost" bytes) 7)
                            (,(concat "\4\1\0\3\11localhost" bytes) 7)))
              (ert-info ((format "%S" case))
                (should (equal (talk hello (car case))
                               (list (refused (cadr case)))))))
            ;; Not SOCKS 5, or with authentication only.
            (should (equal (talk "GET / HTTP/1.1\r\n") '("")))
            (should (equal (talk "\4\1") '("")))
            (should (equal (talk "\5\1\2") '("\5\377")))
            ;; Incomplete requests wait, but not for any amount of data.
            (should (cdr (talk hello "\5\1\0\3\11local")))
            (setf (eglot-trx-download--relay-sent relay) 0)
            (should-not (cdr (talk (make-string 1 5)
                                   (make-string 300000 1))))
            ;; Nor for many connections.
            (setf (eglot-trx-download--relay-sent relay) 0
                  (eglot-trx-download--relay-count relay) 100)
            (should-not (cdr (eglot-trx-download-test--talk relay hello))))
        (eglot-trx-download--stop-relay relay)))))

(provide 'eglot-trx-download-test)
;;; eglot-trx-download-test.el ends here
