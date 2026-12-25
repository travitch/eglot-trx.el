;;; eglot-trx-download.el --- Download files with curl in a sandbox  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tristan Ravitch

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `eglot-trx-download' fetches a URL with curl, which handles TLS, HTTP
;; and compression: data that servers control.  curl is confined by the
;; sandbox profile `downloader': it can neither write files nor start
;; programs, and sees no files but the system's libraries and certificates.
;;
;; Access to the network is controlled by a relay in Emacs, a proxy.  We
;; want to choose the endpoints that can be reached, and the sandbox alone
;; cannot do that: bubblewrap gives a program all of the network or none,
;; and sandbox-exec does not know the names of hosts.  So curl has no
;; network of its own; all it can connect to is a Unix socket on which the
;; relay, a small SOCKS server, listens for this one download.  The relay
;; is the only way out, so it is where access is enforced:
;;
;; - It connects to the host and port of the URL being fetched, and to
;;   nothing else, whatever curl asks for.  This holds even if a server
;;   takes over curl.
;; - It refuses names that turn out to be of this machine or a private
;;   network, before passing on any data.
;; - It does NOT see what is requested from that host.  The rest of the URL
;;   is in the TLS connection between curl and the server.  So it restricts
;;   hosts and ports, not complete URLs.
;;
;; What can be done about complete URLs, Emacs does before curl sees them:
;; curl does not follow redirects, but reports them, and Emacs checks each
;; new URL as it did the first, and starts another curl, with a relay for
;; that URL's host.  A curl that was taken over could still ask the approved
;; host for other pages, but that host is who took it over.
;;
;; `eglot-trx-download--refusal' is the policy, used for URLs and by the
;; relay.  In short: HTTPS on port 443, no user names or IP addresses, and
;; redirects to the same host or `eglot-trx-download-redirect-hosts' only.
;; `eglot-trx-download-local-hosts' has the exceptions.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-util)
(require 'eglot-trx-sandbox-run)

(defgroup eglot-trx-download nil
  "Downloading with curl in a sandbox."
  :group 'eglot-trx
  :prefix "eglot-trx-download-")

(defcustom eglot-trx-download-program "curl"
  "The curl program, version 7.84 or later."
  :type 'string)

(defcustom eglot-trx-download-timeout 30
  "Seconds after which a download is given up, for each redirect."
  :type 'natnum)

(defcustom eglot-trx-download-max-size (* 32 1024 1024)
  "The size in bytes of the largest document downloaded, uncompressed."
  :type 'natnum)

(defcustom eglot-trx-download-redirect-hosts nil
  "Hosts that others may redirect to, a list of names.
Redirects to the same host are always followed.  None of the sites used
by default needs more than that."
  :type '(repeat string)
  :risky t)

(defcustom eglot-trx-download-local-hosts nil
  "Hosts of this machine or a private network to download from.
Each is a string, HOST or HOST:PORT, such as \"localhost:8080\"; HOST is a
name, not an address.  Only for these hosts, addresses of private networks,
unencrypted HTTP and other ports than 443 are allowed."
  :type '(repeat string)
  :risky t)

(defconst eglot-trx-download--max-redirects 5
  "The number of redirects followed.")

(defconst eglot-trx-download--max-url 8192
  "The length of the longest URL accepted.")

(eglot-trx-sandbox-define-profile 'downloader
  :base 'minimal
  :network 'relay
  :read '(libraries
          ;; Programs of Homebrew have their libraries and certificates there.
          "/home/linuxbrew/.linuxbrew"
          (env "SSL_CERT_FILE" nil) (env "SSL_CERT_DIR" nil)
          (env "CURL_CA_BUNDLE" nil))
  :environment '("LANG=C.UTF-8" "SSL_CERT_FILE" "SSL_CERT_DIR" "CURL_CA_BUNDLE")
  :memory (* 1024 1024 1024)
  ;; Not enforced on macOS; see `html-parser'.
  :accept '(hidden-files jit memory))

;;;; What can be accessed

(defun eglot-trx-download--parse (url)
  "Return the endpoint of URL, as (SCHEME HOST PORT), or nil.
It is nil if URL is not plainly one of a host with a name: there is
nothing here that different programs may understand differently."
  (let ((case-fold-search t))
    (when (and (<= (length url) eglot-trx-download--max-url)
               (string-match "\\`\\(https?\\)://\\([a-z0-9][a-z0-9._-]*\\)\\(?::\\([0-9]\\{1,5\\}\\)\\)?\\(?:[/?]\\|\\'\\)"
                             url)
               (not (string-match-p "[^!-~]\\|[\"\\]" url)))
      (let ((scheme (downcase (match-string 1 url)))
            (port (match-string 3 url)))
        (list scheme (downcase (match-string 2 url))
              (cond (port (string-to-number port))
                    ((equal scheme "https") 443)
                    (t 80)))))))

(defun eglot-trx-download--private-p (address)
  "Return non-nil unless ADDRESS is one of the public Internet.
ADDRESS is a vector like those of `process-contact': the four or eight
numbers of an IPv4 or IPv6 address, and the port."
  (cl-flet ((v4-private-p (a b c)
              (or (memq a '(0 10 127)) (>= a 224)
                  (and (= a 100) (<= 64 b 127))
                  (and (= a 169) (= b 254))
                  (and (= a 172) (<= 16 b 31))
                  (and (= a 192) (or (= b 168) (and (= b 0) (= c 0))))
                  (and (= a 198) (<= 18 b 19))))
            (halves (high low) (list (ash high -8) (logand high 255)
                                     (ash low -8))))
    (pcase address
      ((and (pred vectorp) (guard (= 5 (length address))))
       (v4-private-p (aref address 0) (aref address 1) (aref address 2)))
      ((and (pred vectorp) (guard (= 9 (length address))))
       (let ((first (aref address 0)))
         (cond
          ;; IPv4 in IPv6: mapped, compatible (and ::, ::1), translated by
          ;; a gateway, and 6to4.
          ((or (cl-every #'zerop (substring address 0 5))
               (and (= first #x64) (= #xff9b (aref address 1))))
           (or (not (or (memq (aref address 5) '(0 #xffff))
                        (= first #x64)))
               (apply #'v4-private-p (halves (aref address 6) (aref address 7)))))
          ((= first #x2002)
           (apply #'v4-private-p (halves (aref address 1) (aref address 2))))
          ;; Global addresses are in 2000::/3.
          (t (/= #x2000 (logand first #xe000))))))
      (_ t))))

(cl-defun eglot-trx-download--refusal (endpoint &key origin others address)
  "Return why ENDPOINT must not be accessed, a string, or nil if it may.
ENDPOINT is (SCHEME HOST PORT), or nil if it could not be determined.
If ORIGIN is non-nil, ENDPOINT must have its host and port, or one of the
hosts OTHERS.  ADDRESS is the one that the host turned out to have, if
known, as for `eglot-trx-download--private-p'.

This is the whole policy: it is asked before each URL is fetched, and by
the relay when curl asks for a connection, and when that is made."
  (pcase endpoint
    (`(,scheme ,host ,port)
     (let* ((name (format "%s:%s" host port))
            (listed (cl-some (lambda (entry)
                               (member (downcase entry) (list host name)))
                             eglot-trx-download-local-hosts)))
       (cond
        ((string-match-p "\\(?:\\`\\|\\.\\)\\(?:[0-9]+\\|0x[0-9a-f]*\\)\\.?\\'" host)
         (format "%s is an address, not the name of a host" host))
        ((not (or (null origin) (equal (cdr endpoint) (cdr origin))
                  (member host (mapcar #'downcase others))))
         (format "%s is not %s:%s" name (nth 1 origin) (nth 2 origin)))
        (listed nil)
        ((not (equal scheme "https"))
         (format "%s is not accessed by HTTPS, nor in `eglot-trx-download-local-hosts'"
                 name))
        ((/= port 443)
         (format "%s is not in `eglot-trx-download-local-hosts', which other ports than 443 need"
                 name))
        ((and address (eglot-trx-download--private-p address))
         (format "%s is on this machine or a private network, and not in `eglot-trx-download-local-hosts'"
                 name)))))
    (_ "it is not a plain HTTP or HTTPS URL")))

;;;; The relay

;; SOCKS 5 (RFC 1928), as far as curl needs it: connections to names.

(defconst eglot-trx-download--max-pending 65536
  "The bytes that curl may send before its connection is made.")

(defconst eglot-trx-download--max-sent 262144
  "The bytes that curl may send for a download: it only makes requests.")

(defconst eglot-trx-download--max-connections 4
  "The number of connections that curl may make for a download.")

(cl-defstruct (eglot-trx-download--relay
               (:constructor eglot-trx-download--make-relay)
               (:copier nil))
  "What lets one curl process connect to ENDPOINT.
REFUSAL and FAILURE say what went wrong, if something did."
  endpoint directory server (clients nil) (count 0) (sent 0)
  refusal failure)

(defun eglot-trx-download--relay-socket (relay)
  "Return the file name of the socket of RELAY."
  (expand-file-name "s" (eglot-trx-download--relay-directory relay)))

(defun eglot-trx-download--start-relay (endpoint)
  "Return a new relay to ENDPOINT, (SCHEME HOST PORT)."
  (let* ((relay (eglot-trx-download--make-relay :endpoint endpoint))
         ;; The names of sockets must be short.
         (temporary-file-directory (eglot-trx-sandbox--session-directory)))
    (setf (eglot-trx-download--relay-directory relay)
          (make-temp-file "r" t))
    (condition-case err
        (setf (eglot-trx-download--relay-server relay)
              (make-network-process
               :name "eglot-trx-download relay"
               :server 8 :family 'local
               :service (eglot-trx-download--relay-socket relay)
               :coding 'binary :noquery t
               :plist (list :relay relay)
               :filter #'eglot-trx-download--client-filter
               :sentinel #'eglot-trx-download--client-sentinel))
      (error (eglot-trx-download--stop-relay relay)
             (signal (car err) (cdr err))))
    relay))

(defun eglot-trx-download--stop-relay (relay)
  "End RELAY, its connections included."
  (dolist (client (eglot-trx-download--relay-clients relay))
    (eglot-trx-download--close client))
  (when-let* ((server (eglot-trx-download--relay-server relay)))
    (delete-process server))
  (ignore-errors
    (delete-directory (eglot-trx-download--relay-directory relay) t)))

(defun eglot-trx-download--close (client)
  "Close the connection CLIENT of curl, and the one made for it."
  (dolist (process (list client (process-get client :server)))
    (when process
      (set-process-filter process #'ignore)
      (set-process-sentinel process #'ignore)
      (delete-process process))))

(defun eglot-trx-download--client-sentinel (client _event)
  "Note that CLIENT connected, or close it if it ended."
  (let ((relay (process-get client :relay)))
    (cond
     ((not (process-live-p client)) (eglot-trx-download--close client))
     ;; That is the server itself.
     ((eq client (eglot-trx-download--relay-server relay)))
     (t
      (set-process-query-on-exit-flag client nil)
      (push client (eglot-trx-download--relay-clients relay))
      (when (> (cl-incf (eglot-trx-download--relay-count relay))
               eglot-trx-download--max-connections)
        (eglot-trx-download--close client))))))

(defun eglot-trx-download--reply (client code)
  "Answer the request of CLIENT with CODE, and close it unless that is 0."
  (ignore-errors
    (process-send-string client (unibyte-string 5 code 0 1 0 0 0 0 0 0)))
  (unless (eql code 0)
    (eglot-trx-download--close client)))

(defun eglot-trx-download--pass (from to string)
  "Send STRING, which came through the connection FROM, through TO.
Emacs handles other events while TO does not take more.  Nothing is
read from FROM meanwhile: more data would pile up, and its end would
close TO before all of STRING is sent."
  (let ((filter (process-filter from)))
    (set-process-filter from t)
    (unwind-protect
        (process-send-string to string)
      ;; Unless it was closed meanwhile.
      (when (and (eq t (process-filter from)) (process-live-p from))
        (set-process-filter from filter)))))

(defun eglot-trx-download--client-filter (client string)
  "Handle STRING, sent by curl through CLIENT."
  (let ((relay (process-get client :relay)))
    (condition-case nil
        (cond
         ((> (cl-incf (eglot-trx-download--relay-sent relay) (length string))
             eglot-trx-download--max-sent)
          (eglot-trx-download--close client))
         ((eq 'open (process-get client :state))
          (eglot-trx-download--pass client (process-get client :server) string))
         (t
          (let ((pending (concat (process-get client :pending) string)))
            (process-put client :pending pending)
            (if (> (length pending) eglot-trx-download--max-pending)
                (eglot-trx-download--close client)
              (eglot-trx-download--handshake client relay)))))
      ;; A connection ended meanwhile.
      (error (eglot-trx-download--close client)))))

(defun eglot-trx-download--handshake (client relay)
  "Handle what CLIENT has sent to RELAY before it is connected."
  (cl-flet ((byte (n) (aref (process-get client :pending) n))
            (has (n) (>= (length (process-get client :pending)) n))
            (take (n) (process-put client :pending
                                   (substring (process-get client :pending) n))))
    (when (and (null (process-get client :state)) (has 1))
      (cond
       ((/= 5 (byte 0)) (eglot-trx-download--close client))
       ((and (has 2) (has (+ 2 (byte 1))))
        (if (not (cl-loop for i from 2 below (+ 2 (byte 1))
                          thereis (= 0 (byte i))))
            (progn (process-send-string client (unibyte-string 5 255))
                   (eglot-trx-download--close client))
          (take (+ 2 (byte 1)))
          (process-put client :state 'greeted)
          ;; No authentication.
          (process-send-string client (unibyte-string 5 0))))))
    (when (and (eq 'greeted (process-get client :state)) (has 4))
      (cond
       ((not (and (= 5 (byte 0)) (= 1 (byte 1))))
        (eglot-trx-download--reply client 7))
       ;; Addresses, which the policy does not allow.
       ((/= 3 (byte 3))
        (setf (eglot-trx-download--relay-refusal relay)
              "curl asked for an address")
        (eglot-trx-download--reply client 8))
       ((and (has 5) (has (+ 7 (byte 4))))
        (let* ((end (+ 5 (byte 4)))
               (host (downcase (substring (process-get client :pending) 5 end)))
               (port (+ (* 256 (byte end)) (byte (1+ end)))))
          (take (+ 2 end))
          (eglot-trx-download--connect client relay host port)))))))

(defun eglot-trx-download--connect (client relay host port)
  "Connect CLIENT to HOST and PORT if RELAY is for that."
  (let* ((endpoint (eglot-trx-download--relay-endpoint relay))
         (asked (list (car endpoint) host port)))
    (if-let* ((refusal (eglot-trx-download--refusal asked :origin endpoint)))
        (progn (setf (eglot-trx-download--relay-refusal relay) refusal)
               (eglot-trx-download--reply client 2))
      (process-put client :state 'connecting)
      (condition-case err
          (process-put
           client :server
           (make-network-process
            :name "eglot-trx-download connection"
            :host host :service port :nowait t
            :coding 'binary :noquery t
            :plist (list :client client)
            :filter #'eglot-trx-download--server-filter
            :sentinel #'eglot-trx-download--server-sentinel))
        (:success (eglot-trx-download--watch client))
        (error (setf (eglot-trx-download--relay-failure relay)
                     (error-message-string err))
               (eglot-trx-download--reply client 4))))))

(defun eglot-trx-download--watch (client)
  "Answer CLIENT if the host that it asked for has no address.
Emacs then sets the status of the connection, but runs no sentinel."
  (when (and (process-live-p client)
             (eq 'connecting (process-get client :state)))
    (let ((server (process-get client :server)))
      (if (process-live-p server)
          (run-at-time 0.1 nil #'eglot-trx-download--watch client)
        (eglot-trx-download--server-sentinel server "no such host")))))

(defun eglot-trx-download--server-filter (server string)
  "Pass STRING, sent by the host through SERVER, on to curl."
  (let ((client (process-get server :client)))
    (condition-case nil
        (when (eq 'open (process-get client :state))
          (eglot-trx-download--pass server client string))
      (error (eglot-trx-download--close client)))))

(defun eglot-trx-download--server-sentinel (server event)
  "Handle EVENT, that the connection SERVER was made or ended."
  (let* ((client (process-get server :client))
         (relay (process-get client :relay)))
    (cond
     ((string-prefix-p "open" event)
      (if-let* ((refusal (eglot-trx-download--refusal
                          (eglot-trx-download--relay-endpoint relay)
                          :address (or (process-contact server :remote) 'unknown))))
          (progn (setf (eglot-trx-download--relay-refusal relay) refusal)
                 (eglot-trx-download--reply client 2))
        (process-put client :state 'open)
        (eglot-trx-download--reply client 0)
        (let ((pending (process-get client :pending)))
          (process-put client :pending nil)
          (unless (string-empty-p pending)
            (ignore-errors (process-send-string server pending))))))
     ((process-live-p server))
     ((eq 'connecting (process-get client :state))
      (setf (eglot-trx-download--relay-failure relay)
            (format "cannot connect to %s: %s"
                    (nth 1 (eglot-trx-download--relay-endpoint relay))
                    (string-trim event)))
      (eglot-trx-download--reply client 5))
     (t (eglot-trx-download--close client)))))

;;;; curl

(defvar eglot-trx-download--checked nil
  "The file name of the program last found to be a curl that works.")

(defun eglot-trx-download--curl (relayed)
  "Return the file name of curl, or signal an error.
RELAYED is whether it must be able to connect to a relay."
  (let ((file (or (executable-find eglot-trx-download-program)
                  (error "Program `%s' not found: install curl 7.84 or later, which downloads need"
                         eglot-trx-download-program))))
    (unless (or (not relayed) (equal file eglot-trx-download--checked))
      (let ((version
             (with-temp-buffer
               (let ((default-directory "/"))
                 (ignore-errors (call-process file nil t nil "-q" "--version")))
               (goto-char (point-min))
               (and (looking-at "curl \\([0-9]+\\(?:\\.[0-9]+\\)*\\)")
                    (match-string 1)))))
        ;; Older ones cannot connect to a SOCKS proxy by a Unix socket.
        (unless (and version (version<= "7.84.0" version))
          (error "%s is %s: install curl 7.84 or later, which downloads need"
                 file (if version (concat "curl " version) "not curl"))))
      (setq eglot-trx-download--checked file))
    file))

(defun eglot-trx-download--config (&rest options)
  "Return a configuration file for curl with OPTIONS.
That is a list of names and values: strings, numbers, or t for options
without a value."
  (cl-loop for (name value) on options by #'cddr
           concat (pcase value
                    ('t (format "%s\n" name))
                    ((pred numberp) (format "%s = %d\n" name value))
                    (_ (when (string-match-p "[\0-\x1f\x7f]" value)
                         (error "Invalid value for curl: %S" value))
                       (format "%s = \"%s\"\n" name
                               (replace-regexp-in-string "[\"\\]" "\\\\\\&"
                                                         value))))))

(defconst eglot-trx-download--report "eglot-trx-download:"
  "What precedes curl's report in its error output.")

(defun eglot-trx-download--parse-report (errors)
  "Return (CODE . REDIRECT) reported at the end of ERRORS, or nil.
REDIRECT is a URL or nil."
  (when (string-match (concat "\\(?:\\`\\|\n\\)"
                              (regexp-quote eglot-trx-download--report)
                              "\\([0-9]\\{3\\}\\) \\(.*\\)\n?\\'")
                      errors)
    (let ((redirect (match-string 2 errors)))
      (cons (string-to-number (match-string 1 errors))
            (and (not (string-empty-p redirect)) redirect)))))

(defun eglot-trx-download--relayed-p ()
  "Return non-nil if curl is to connect to a relay.
On systems without Unix sockets, there is no sandbox either."
  (or (not (eq 'none (eglot-trx-sandbox--backend)))
      (featurep 'make-network-process '(:family local))))

(defun eglot-trx-download--normalize (url)
  "Return URL without its fragment, and with unusual characters encoded."
  (replace-regexp-in-string
   "[^!-~]\\|[\"\\]" #'url-hexify-string
   (substring url 0 (string-search "#" url)) t t))

(defun eglot-trx-download--curl-config (url endpoint relay max-size timeout)
  "Return the configuration of curl to fetch URL, of ENDPOINT, through RELAY.
RELAY may be nil.  MAX-SIZE and TIMEOUT are as for `eglot-trx-download'."
  (concat
   (eglot-trx-download--config
    "url" url
    ;; Neither patterns in the URL nor other protocols.
    "globoff" t
    "proto" (concat "=" (car endpoint))
    "max-time" timeout
    "max-filesize" max-size
    "compressed" t
    "silent" t
    "show-error" t
    "user-agent" "eglot-trx"
    ;; curl itself replaces the \n.
    "write-out" (concat "%{stderr}\\n" eglot-trx-download--report
                        "%{http_code} %{redirect_url}\\n"))
   (when relay
     (eglot-trx-download--config
      "proxy" (concat "socks5h://localhost"
                      (url-hexify-string
                       (eglot-trx-download--relay-socket relay)
                       url-path-allowed-chars))
      ;; Whatever the environment says.
      "noproxy" ""))))

(cl-defun eglot-trx-download (url done &key
                                  (max-size eglot-trx-download-max-size)
                                  (timeout eglot-trx-download-timeout))
  "Download URL, then call DONE with STATUS and DATA.
STATUS is `ok', and DATA the document, a unibyte string; or `error', and
DATA a message such as \"HTTP 404\"; or `refused', and DATA a message, if it
is not for the server's sake that this failed: URL or a redirect is not
allowed, or curl or the sandbox does not work.  The document can have
MAX-SIZE bytes, and each redirect take TIMEOUT seconds.

Return a function that cancels the download.  If the download cannot be
started, DONE is called before this returns."
  (let ((origin nil) (hops 0) (cancel #'ignore) (over nil))
    (cl-labels
        ((finish (status data)
           (unless over
             (setq over t)
             (funcall done status data)))
         (fetch (url)
           (let* ((url (eglot-trx-download--normalize url))
                  (endpoint (eglot-trx-download--parse url))
                  (refusal (eglot-trx-download--refusal
                            endpoint :origin origin
                            :others eglot-trx-download-redirect-hosts)))
             (cond
              ((and refusal origin)
               (finish 'refused
                       (if (and endpoint
                                (not (equal (cdr endpoint) (cdr origin)))
                                (not (member (nth 1 endpoint)
                                             eglot-trx-download-redirect-hosts)))
                           (format "%s redirects to %s, which is not in `eglot-trx-download-redirect-hosts'"
                                   (nth 1 origin) (nth 1 endpoint))
                         (format "%s redirects to a URL that is not allowed: %s"
                                 (nth 1 origin) refusal))))
              (refusal (finish 'refused
                               (format "Not downloading %s: %s"
                                       (truncate-string-to-width url 200)
                                       refusal)))
              (t
               (unless origin (setq origin endpoint))
               (condition-case err
                   (start url endpoint)
                 (error (finish 'refused (error-message-string err))))))))
         (start (url endpoint)
           (let* ((relayed (eglot-trx-download--relayed-p))
                  (curl (eglot-trx-download--curl relayed))
                  (relay (and relayed (eglot-trx-download--start-relay endpoint)))
                  (stop #'ignore)
                  (started nil))
             (unwind-protect
                 (setq stop
                       (eglot-trx-sandbox-run
                        'downloader (list curl "-q" "--config" "-")
                        (lambda (status output errors)
                          (when relay (eglot-trx-download--stop-relay relay))
                          (unless over
                            (ended url relay status output errors)))
                        :input (eglot-trx-download--curl-config
                                url endpoint relay max-size timeout)
                        :read (list curl)
                        :socket (and relay
                                     (eglot-trx-download--relay-socket relay))
                        :max-size max-size
                        ;; curl should say itself that it took too long.
                        :timeout (+ timeout 2))
                       started t)
               (when (and relay (not started))
                 (eglot-trx-download--stop-relay relay)))
             (setq cancel (lambda ()
                            (funcall stop)
                            (when relay
                              (eglot-trx-download--stop-relay relay))))))
         (ended (url relay status output errors)
           (let* ((report (eglot-trx-download--parse-report errors))
                  (code (car report)))
             (cond
              ((and relay (eglot-trx-download--relay-refusal relay))
               (finish 'refused (format "Not downloading %s: %s" url
                                        (eglot-trx-download--relay-refusal relay))))
              ((or (eq status 'size) (eql status 63))
               (finish 'error (format "%s is larger than %s" url
                                      (file-size-human-readable max-size))))
              ((and relay (eglot-trx-download--relay-failure relay))
               (finish 'error (eglot-trx-download--relay-failure relay)))
              ((eql status 0)
               (cond
                ((eql code 200) (finish 'ok output))
                ((not (and (memq code '(301 302 303 307 308)) (cdr report)))
                 (finish 'error (if code (format "HTTP %s" code)
                                  "curl did not report what it did")))
                ((> (cl-incf hops) eglot-trx-download--max-redirects)
                 (finish 'error "too many redirects"))
                (t (fetch (cdr report)))))
              (t
               (let ((errors (if (string-match "^curl: ([0-9]+) .+$" errors)
                                 ;; Advice may follow.
                                 (match-string 0 errors)
                               (replace-regexp-in-string
                                (concat "^" (regexp-quote
                                             eglot-trx-download--report)
                                        ".*")
                                "" errors))))
                 ;; Without a report, it is not curl that failed.
                 (finish (if (or report (eq status 'time)) 'error 'refused)
                         (eglot-trx-sandbox-run-describe "curl" status errors))))))))
      (fetch url))
    (lambda ()
      (setq over t)
      (funcall cancel))))

(provide 'eglot-trx-download)
;;; eglot-trx-download.el ends here
