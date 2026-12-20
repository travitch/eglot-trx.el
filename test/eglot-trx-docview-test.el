;;; eglot-trx-docview-test.el --- Unit tests for the documentation view  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of the documentation view that need no language server or
;; network: the view engine with test sources, the DevDocs source on
;; fixture documents, and the Rust and Python backends on fixture files.

;;; Code:

(require 'ert)
(require 'eglot-trx)
(require 'eglot-trx-docview)
(require 'python)

(defvar devdocs-data-dir)
(defvar devdocs-current-docs)

(defconst eglot-trx-docview-test--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the test fixtures.")

;;;; Test sources

(define-derived-mode eglot-trx-docview-test-mode prog-mode "DocTest"
  "Major mode of the buffers documented by the test sources.")

(defvar eglot-trx-docview-test--renders 0
  "Number of times the `test-sync' source rendered.")

(defvar eglot-trx-docview-test--requests 0
  "Number of requests of the `test-sync' source.")

(defvar eglot-trx-docview-test--async nil
  "Pending requests of the `test-async' source: (SUBJECT . DONE), newest first.")

(eglot-trx-docview-define-source
 'test-sync
 :title "Sync"
 :order 20
 :delay 0
 :request (lambda (subject done)
            (cl-incf eglot-trx-docview-test--requests)
            (funcall done 'ok (and (not (equal (plist-get subject :symbol)
                                               "nodoc"))
                                   (format "doc of %s"
                                           (car (plist-get subject :names)))))
            nil)
 :key #'identity
 :render (lambda (payload)
           (cl-incf eglot-trx-docview-test--renders)
           payload))

(eglot-trx-docview-define-source
 'test-async
 :title "Async"
 :order 10
 :delay 0
 :request (lambda (subject done)
            (push (cons subject done) eglot-trx-docview-test--async)
            nil)
 :render #'identity)

(defun eglot-trx-docview-test--settle (&optional pred)
  "Run timers until PRED (default: no section pending) holds, or 3s pass."
  (let ((end (+ (float-time) 3))
        (pred (or pred
                  (lambda ()
                    (let ((view eglot-trx-docview--following))
                      (and view
                           (not (cl-some
                                 (lambda (s)
                                   (and (eglot-trx-docview--section-pending s)
                                        (not (eq (eglot-trx-docview--section-source
                                                  s)
                                                 'test-async))))
                                 (eglot-trx-docview--view-sections view)))))))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.01))
    (accept-process-output nil 0.01)
    (funcall pred)))

(defun eglot-trx-docview-test--answer (payload &optional which)
  "Answer the newest (or WHICH-th newest) `test-async' request with PAYLOAD."
  (funcall (cdr (nth (or which 0) eglot-trx-docview-test--async)) 'ok payload))

(defun eglot-trx-docview-test--text (&optional view)
  "Return the text of VIEW (default: the following view)."
  (with-current-buffer (eglot-trx-docview--view-buffer
                        (or view eglot-trx-docview--following))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun eglot-trx-docview-test--move (string)
  "Move point to the start of STRING, as a command would."
  (goto-char (point-min))
  (search-forward string)
  (goto-char (match-beginning 0))
  (run-hooks 'post-command-hook))

(defun eglot-trx-docview-test--to-blank ()
  "Move point to the first empty line, as a command would."
  (goto-char (point-min))
  (search-forward "\n\n")
  (backward-char 1)
  (run-hooks 'post-command-hook))

(defun eglot-trx-docview-test--cleanup ()
  "Kill all views and reset the global state."
  (dolist (view (cons eglot-trx-docview--following eglot-trx-docview--pinned))
    (when (eglot-trx-docview--live-p view)
      (kill-buffer (eglot-trx-docview--view-buffer view))))
  (setq eglot-trx-docview--following nil
        eglot-trx-docview--pinned nil
        eglot-trx-docview--hidden-pinned nil
        eglot-trx-docview--last-buffer nil)
  (when (get-buffer "*docview-test*")
    (kill-buffer "*docview-test*"))
  (delete-other-windows))

(defmacro eglot-trx-docview-test--with-buffer (text &rest body)
  "Run BODY in a buffer with TEXT, documented by the test sources."
  (declare (indent 1) (debug t))
  `(let ((eglot-trx-docview-sources-alist
          '((eglot-trx-docview-test-mode test-sync test-async)))
         (eglot-trx-docview-subject-functions nil)
         (eglot-trx-docview-display 'side-window)
         (eglot-trx-docview-dim-delay 0.05)
         (eglot-trx-docview-test--async nil)
         (eglot-trx-docview-test--renders 0)
         (eglot-trx-docview-test--requests 0))
     (unwind-protect
         (with-current-buffer (get-buffer-create "*docview-test*")
           (erase-buffer)
           (insert ,text)
           (eglot-trx-docview-test-mode)
           (set-window-buffer (selected-window) (current-buffer))
           (goto-char (point-min))
           ,@body)
       (eglot-trx-docview-test--cleanup))))

;;;; The view engine

(ert-deftest eglot-trx-docview-test-follow ()
  "The following view shows sections in order and follows point."
  (eglot-trx-docview-test--with-buffer "alpha beta\n\ngamma\n"
    (eglot-trx-docview-display)
    (should eglot-trx-docview-mode)
    (should (eglot-trx-docview-test--settle))
    (should (get-buffer-window "*eglot-trx-docs*"))
    (should (equal (eglot-trx-docview-test--text) "Sync\ndoc of alpha\n\n"))
    ;; The async section comes first, by its order, once answered.
    (eglot-trx-docview-test--answer "async alpha")
    (should (equal (eglot-trx-docview-test--text)
                   "Async\nasync alpha\n\nSync\ndoc of alpha\n\n"))
    ;; Following point.
    (eglot-trx-docview-test--move "beta")
    (should (eglot-trx-docview-test--settle))
    (should (string-search "doc of beta" (eglot-trx-docview-test--text)))
    ;; The async section is outdated, then dimmed while it waits.
    (should (eglot-trx-docview-test--settle
             (lambda () (string-search "updating" (eglot-trx-docview-test--text)))))
    (with-current-buffer "*eglot-trx-docs*"
      (goto-char (point-min))
      (search-forward "async alpha")
      (should (memq 'eglot-trx-docview-outdated
                    (ensure-list (get-text-property (match-beginning 0)
                                                    'face)))))
    ;; An answer to the request for the old location is ignored.
    (eglot-trx-docview-test--answer "stale" 1)
    (should-not (string-search "stale" (eglot-trx-docview-test--text)))
    (eglot-trx-docview-test--answer "async beta")
    (should (equal (eglot-trx-docview-test--text)
                   "Async\nasync beta\n\nSync\ndoc of beta\n\n"))))

(ert-deftest eglot-trx-docview-test-location ()
  "Moving within a symbol or off symbols does not relocate the view."
  (eglot-trx-docview-test--with-buffer "alpha beta\n\ngamma\n"
    (eglot-trx-docview-display)
    (should (eglot-trx-docview-test--settle))
    (let ((requests eglot-trx-docview-test--requests))
      (forward-char 2)
      (run-hooks 'post-command-hook)
      (should (eglot-trx-docview-test--settle))
      (should (= requests eglot-trx-docview-test--requests))
      ;; The empty line: the view keeps showing alpha.
      (eglot-trx-docview-test--to-blank)
      (should (eglot-trx-docview-test--settle))
      (should (= requests eglot-trx-docview-test--requests))
      (should (string-search "doc of alpha" (eglot-trx-docview-test--text))))))

(ert-deftest eglot-trx-docview-test-key-reuse ()
  "A payload with the same key is not rendered again."
  (eglot-trx-docview-test--with-buffer "alpha alpha beta\n"
    (eglot-trx-docview-display)
    (should (eglot-trx-docview-test--settle))
    (should (= 1 eglot-trx-docview-test--renders))
    (eglot-trx-docview-test--move " alpha")
    (forward-char 1)
    (run-hooks 'post-command-hook)
    (should (eglot-trx-docview-test--settle))
    (should (= 1 eglot-trx-docview-test--renders))
    (eglot-trx-docview-test--move "beta")
    (should (eglot-trx-docview-test--settle))
    (should (= 2 eglot-trx-docview-test--renders))
    ;; Refreshing renders again.
    (with-current-buffer "*eglot-trx-docs*"
      (eglot-trx-docview-refresh))
    (should (eglot-trx-docview-test--settle))
    (should (= 3 eglot-trx-docview-test--renders))))

(ert-deftest eglot-trx-docview-test-empty ()
  "Without documentation, the view says so."
  (eglot-trx-docview-test--with-buffer "nodoc   \n"
    (eglot-trx-docview-display)
    (should (eglot-trx-docview-test--settle))
    (eglot-trx-docview-test--answer nil)
    (should (equal (eglot-trx-docview-test--text) "No documentation here.\n"))
    ;; At a place without symbol, explicitly displayed.
    (goto-char (point-max))
    (eglot-trx-docview-display)
    (should (eglot-trx-docview-test--settle))
    (should (equal (eglot-trx-docview-test--text) "No documentation here.\n"))))

(ert-deftest eglot-trx-docview-test-pin ()
  "Pinning, copying, following and toggling views."
  (eglot-trx-docview-test--with-buffer "alpha beta gamma\n"
    (eglot-trx-docview-display)
    (should (eglot-trx-docview-test--settle))
    (let ((source (current-buffer)))
      ;; Pin: the view stays on alpha.
      (eglot-trx-docview-pin)
      (should-not eglot-trx-docview--following)
      (should (= 1 (length eglot-trx-docview--pinned)))
      (let ((pinned (car eglot-trx-docview--pinned)))
        (should (string-match-p "alpha"
                                (buffer-name (eglot-trx-docview--view-buffer
                                              pinned))))
        (eglot-trx-docview-test--move "beta")
        (should (string-search "doc of alpha"
                               (eglot-trx-docview-test--text pinned)))
        ;; A new following view, and a copy pinned at gamma.
        (eglot-trx-docview-display)
        (should (eglot-trx-docview-test--settle))
        (should (string-search "doc of beta" (eglot-trx-docview-test--text)))
        (eglot-trx-docview-test--move "gamma")
        (should (eglot-trx-docview-test--settle))
        (eglot-trx-docview-pin-copy)
        (should (= 2 (length eglot-trx-docview--pinned)))
        (let ((copy (car eglot-trx-docview--pinned)))
          (should (eglot-trx-docview-test--settle))
          (should (string-search "doc of gamma"
                                 (eglot-trx-docview-test--text copy)))
          ;; Pinned views are refreshed after edits.
          (let ((eglot-trx-docview-pinned-refresh-delay 0))
            (goto-char (point-min))
            (insert "x")
            (should (eglot-trx-docview-test--settle
                     (lambda ()
                       (string-search "doc of xalpha"
                                      (eglot-trx-docview-test--text pinned))))))
          ;; Toggle hides everything, then shows it again.
          (eglot-trx-docview-toggle)
          (should-not (get-buffer-window "*eglot-trx-docs*"))
          (should-not (get-buffer-window (eglot-trx-docview--view-buffer
                                          copy)))
          (with-current-buffer source (eglot-trx-docview-toggle))
          (should (get-buffer-window "*eglot-trx-docs*"))
          (should (get-buffer-window (eglot-trx-docview--view-buffer copy)))
          ;; Following again from a pinned view replaces it.
          (with-current-buffer (eglot-trx-docview--view-buffer copy)
            (eglot-trx-docview-follow))
          (should-not (eglot-trx-docview--live-p copy))
          (should (= 1 (length eglot-trx-docview--pinned))))))))

(ert-deftest eglot-trx-docview-test-posframe ()
  "The posframe shows with content at a symbol and hides elsewhere."
  (eglot-trx-docview-test--with-buffer "alpha beta\n\nnodoc\n"
    (let ((shown nil) (calls nil))
      (cl-letf (((symbol-function 'eglot-trx-docview--want-posframe-p)
                 (lambda () t))
                ((symbol-function 'posframe-show)
                 (lambda (buffer &rest args)
                   (setq shown t)
                   (push (cons buffer args) calls)))
                ((symbol-function 'posframe-hide)
                 (lambda (_) (setq shown nil)))
                ((symbol-function 'posframe-delete-frame) #'ignore))
        (let ((eglot-trx-docview-display 'posframe))
          (eglot-trx-docview-toggle)
          (should (eglot-trx-docview-test--settle))
          (should shown)
          (should (eq 'posframe (eglot-trx-docview--view-display
                                 eglot-trx-docview--following)))
          (should-not (get-buffer-window "*eglot-trx-docs*"))
          (should (= (plist-get (cdar calls) :position) (point-min)))
          (should-not (plist-get (cdar calls) :poshandler))
          ;; Off symbols, hidden; on the next symbol, shown there.
          (eglot-trx-docview-test--to-blank)
          (should-not shown)
          (eglot-trx-docview-test--move "beta")
          (should (eglot-trx-docview-test--settle))
          (should shown)
          (should (= (plist-get (cdar calls) :position) 7))
          ;; Nothing to show: hidden.
          (eglot-trx-docview-test--move "nodoc")
          (should (eglot-trx-docview-test--settle))
          (eglot-trx-docview-test--answer nil)
          (should-not shown)
          ;; At a fixed place.
          (let ((eglot-trx-docview-posframe-poshandler #'ignore))
            (eglot-trx-docview-test--move "alpha")
            (should (eglot-trx-docview-test--settle))
            (should shown)
            (should (eq #'ignore (plist-get (cdar calls) :poshandler))))
          ;; Toggling hides it.
          (eglot-trx-docview-toggle)
          (should-not shown)
          (should-not (eglot-trx-docview--shown-p
                       eglot-trx-docview--following))
          ;; Pinning copies it to a window at its location.
          (eglot-trx-docview-toggle)
          (should (eglot-trx-docview-test--settle))
          (eglot-trx-docview-test--move "beta")
          (should (eglot-trx-docview-test--settle))
          (goto-char (point-max))
          (eglot-trx-docview-pin)
          (should-not shown)
          (let ((pinned (car eglot-trx-docview--pinned)))
            (should (get-buffer-window (eglot-trx-docview--view-buffer pinned)))
            (should (eglot-trx-docview-test--settle))
            (should (string-search "doc of beta"
                                   (eglot-trx-docview-test--text pinned)))))))))

;;;; Subjects

(ert-deftest eglot-trx-docview-test-subject ()
  "Subject functions run in order; a failing one is skipped."
  (with-temp-buffer
    (insert "foo.bar baz")
    (goto-char 5)
    (let* ((eglot-trx-docview-subject-functions
            (list (lambda (subject done)
                    (funcall done (eglot-trx-docview-add-names
                                   subject "foo.bar"))
                    nil)
                  (lambda (_subject _done) (error "Oops"))
                  (lambda (subject done)
                    (run-with-timer 0 nil done
                                    (plist-put subject :extra 1))
                    nil)))
           (result 'none)
           (inhibit-message t))
      (eglot-trx-docview--resolve-subject (lambda (s) (setq result s)))
      (should (eglot-trx-docview-test--settle (lambda () (not (eq result 'none)))))
      (should (equal (plist-get result :names) '("foo.bar" "bar")))
      (should (equal (plist-get result :symbol) "bar"))
      (should (eq (plist-get result :extra) 1))
      (should (eq (plist-get result :buffer) (current-buffer)))
      ;; No symbol: no subject.
      (goto-char (point-max))
      (insert " ")
      (setq result 'none)
      (let ((eglot-trx-docview-subject-functions nil))
        (eglot-trx-docview--resolve-subject (lambda (s) (setq result s))))
      (should (null result))
      ;; Cancelled: DONE is never called.
      (goto-char 5)
      (setq result 'none)
      (funcall (eglot-trx-docview--resolve-subject (lambda (s) (setq result s))))
      (accept-process-output nil 0.05)
      (should (eq result 'none)))))

;;;; Fetching and HTML

(ert-deftest eglot-trx-docview-test-fetch ()
  "Local files are read; without network, remote URLs give nothing."
  (let ((file (expand-file-name "rustdoc/demo/struct.Thing.html"
                                eglot-trx-docview-test--fixtures))
        (eglot-trx-docview--cache (eglot-trx-cache-memory-create))
        result)
    (eglot-trx-docview-fetch (concat "file://" file "#method.new")
                             (lambda (status body) (setq result (cons status body))))
    (should (eq (car result) 'ok))
    (should (string-search "Makes a new thing" (cdr result)))
    (eglot-trx-docview-fetch "file:///nonexistent/x.html"
                             (lambda (status body) (setq result (cons status body))))
    (should (eq (car result) 'error))
    (let ((eglot-trx-docview-network nil))
      (eglot-trx-docview-fetch "https://example.invalid/x"
                               (lambda (status body)
                                 (setq result (cons status body))))
      (should (equal result '(ok))))
    ;; Cached bodies are used, network or not.
    (eglot-trx-cache-put eglot-trx-docview--cache "https://example.invalid/y"
                         '(ok . "cached") 60)
    (let ((eglot-trx-docview-network nil))
      (eglot-trx-docview-fetch "https://example.invalid/y#frag"
                               (lambda (status body)
                                 (setq result (cons status body))))
      (should (equal result '(ok . "cached"))))))

;; Remote fetches go through `eglot-trx-docview--retrieve', stubbed
;; here: the tests finish them with `eglot-trx-docview--finish'.
(defmacro eglot-trx-docview-test--with-retrieve (started &rest body)
  "Run BODY with fetches recorded in STARTED, a list of (URL . CANCELLED)."
  (declare (indent 1) (debug t))
  `(let ((,started nil)
         (eglot-trx-docview--cache (eglot-trx-cache-memory-create))
         (eglot-trx-docview--inflight (make-hash-table :test #'equal))
         (eglot-trx-docview-network t))
     (cl-letf (((symbol-function 'eglot-trx-docview--retrieve)
                (lambda (url)
                  (let ((cell (cons url nil)))
                    (push cell ,started)
                    (lambda () (setcdr cell 'cancelled))))))
       ,@body)))

(ert-deftest eglot-trx-docview-test-fetch-dedup ()
  "Requests for a URL being fetched share the fetch."
  (eglot-trx-docview-test--with-retrieve started
    (let (a b)
      (eglot-trx-docview-fetch "https://x.test/p#one"
                               (lambda (s d) (setq a (cons s d))))
      (eglot-trx-docview-fetch "https://x.test/p#two"
                               (lambda (s d) (setq b (cons s d))))
      (should (equal started '(("https://x.test/p"))))
      (eglot-trx-docview--finish "https://x.test/p" 'ok "body")
      (should (equal a '(ok . "body")))
      (should (equal b '(ok . "body")))
      (should (= 0 (hash-table-count eglot-trx-docview--inflight)))
      ;; Now cached: no new fetch.
      (eglot-trx-docview-fetch "https://x.test/p" (lambda (s d) (setq a (cons s d))))
      (should (= 1 (length started))))))

(ert-deftest eglot-trx-docview-test-fetch-cancel ()
  "A fetch is aborted only when every request for it is cancelled."
  (eglot-trx-docview-test--with-retrieve started
    (let* (a b
           (cancel-a (eglot-trx-docview-fetch "https://x.test/q"
                                              (lambda (s d) (setq a (cons s d)))))
           (cancel-b (eglot-trx-docview-fetch "https://x.test/q"
                                              (lambda (s d) (setq b (cons s d))))))
      (funcall cancel-a)
      (should-not (cdar started))
      (eglot-trx-docview--finish "https://x.test/q" 'ok "body")
      (should-not a)
      (should (equal b '(ok . "body")))
      ;; Both cancelled: the fetch is aborted, nothing is cached.
      (setq a nil b nil)
      (let ((c1 (eglot-trx-docview-fetch "https://x.test/r"
                                         (lambda (s d) (setq a (cons s d)))))
            (c2 (eglot-trx-docview-fetch "https://x.test/r"
                                         (lambda (s d) (setq b (cons s d))))))
        (funcall c1)
        (funcall c2)
        (funcall c2))
      (should (eq (cdar started) 'cancelled))
      (should (= 0 (hash-table-count eglot-trx-docview--inflight)))
      (eglot-trx-docview--finish "https://x.test/r" 'ok "late")
      (should-not (or a b))
      (should-not (eglot-trx-cache-get eglot-trx-docview--cache "https://x.test/r"))
      ;; A new request starts a new fetch.
      (eglot-trx-docview-fetch "https://x.test/r" #'ignore)
      (should (equal (caar started) "https://x.test/r"))
      (should-not (cdar started)))))

(ert-deftest eglot-trx-docview-test-fetch-failure ()
  "Failures are remembered for `eglot-trx-docview-failure-ttl'."
  (eglot-trx-docview-test--with-retrieve started
    (let ((now 1000.0) result)
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now)))
        (eglot-trx-docview-fetch "https://x.test/missing"
                                 (lambda (s d) (setq result (cons s d))))
        (eglot-trx-docview--finish "https://x.test/missing" 'error "HTTP 404")
        (should (equal result '(error . "HTTP 404")))
        ;; Not fetched again for an hour, even offline.
        (setq now 4599.0 result nil)
        (let ((eglot-trx-docview-network nil))
          (eglot-trx-docview-fetch "https://x.test/missing"
                                   (lambda (s d) (setq result (cons s d)))))
        (should (equal result '(error . "HTTP 404")))
        (should (= 1 (length started)))
        ;; Then fetched again.
        (setq now 4601.0)
        (eglot-trx-docview-fetch "https://x.test/missing" #'ignore)
        (should (= 2 (length started)))
        (eglot-trx-docview--finish "https://x.test/missing" 'ok "found")
        ;; Clearing the cache forgets results.
        (let ((inhibit-message t))
          (eglot-trx-docview-clear-cache))
        (eglot-trx-docview-fetch "https://x.test/missing" #'ignore)
        (should (= 3 (length started)))))))

(ert-deftest eglot-trx-docview-test-fetch-sync-error ()
  "A fetch failing at once still answers and leaves nothing in flight."
  (let ((eglot-trx-docview--cache (eglot-trx-cache-memory-create))
        (eglot-trx-docview--inflight (make-hash-table :test #'equal))
        (eglot-trx-docview-network t)
        result)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (&rest _) (error "No network"))))
      (eglot-trx-docview-fetch "https://x.test/s"
                               (lambda (s d) (setq result (cons s d)))))
    (should (equal result '(error . "No network")))
    (should (= 0 (hash-table-count eglot-trx-docview--inflight)))
    (should (equal (eglot-trx-cache-get eglot-trx-docview--cache
                                        "https://x.test/s")
                   '(error . "No network")))))

(defun eglot-trx-docview-test--render (dom)
  "Render DOM as plain text."
  (substring-no-properties
   (let ((eglot-trx-docview-fill-width 70))
     (eglot-trx-docview-render-html dom))))

(ert-deftest eglot-trx-docview-test-anchor-block ()
  "The block documenting an anchor, for the usual page structures."
  (let ((dom (eglot-trx-docview-parse-html
              (concat "<h2 id=a>A</h2><p>one</p><h3>sub</h3><p>two</p>"
                      "<h2>B</h2><p>three</p>"
                      "<dl><dt id=d>term</dt><dd>def</dd></dl><p>after</p>"))))
    (let ((text (eglot-trx-docview-test--render
                 (eglot-trx-docview-anchor-block dom "a"))))
      (should (string-search "one" text))
      (should (string-search "two" text))
      (should-not (string-search "three" text)))
    (let ((text (eglot-trx-docview-test--render
                 (eglot-trx-docview-anchor-block dom "d"))))
      (should (string-search "term" text))
      (should (string-search "def" text))
      (should-not (string-search "after" text)))
    (should-not (eglot-trx-docview-anchor-block dom "missing"))))

;;;; DevDocs

(defmacro eglot-trx-docview-test--with-devdocs (&rest body)
  "Run BODY with the fixture DevDocs documents installed."
  (declare (indent 0) (debug t))
  `(let ((devdocs-data-dir (expand-file-name "devdocs"
                                             eglot-trx-docview-test--fixtures)))
     ,@body))

(defun eglot-trx-docview-test--devdocs (mode names)
  "Return the rendered DevDocs section for NAMES in a buffer of MODE."
  (with-temp-buffer
    (delay-mode-hooks (funcall mode))
    (let (result)
      (eglot-trx-docview-devdocs--request (list :names names)
                                          (lambda (status payload)
                                            (setq result (cons status payload))))
      (eglot-trx-docview-test--settle (lambda () result))
      (should (eq (car result) 'ok))
      (and (cdr result)
           (substring-no-properties
            (let ((eglot-trx-docview-fill-width 70))
              (eglot-trx-docview-devdocs--render (cdr result))))))))

(ert-deftest eglot-trx-docview-test-devdocs-docs ()
  "The documents searched depend on the mode and `devdocs-current-docs'."
  (eglot-trx-docview-test--with-devdocs
    (with-temp-buffer
      (delay-mode-hooks (python-mode))
      (should (equal (mapcar (lambda (m) (alist-get 'slug m))
                             (eglot-trx-docview-devdocs--docs))
                     '("python~3.14" "python~3.13")))
      (setq-local devdocs-current-docs '("python~3.13"))
      (should (equal (mapcar (lambda (m) (alist-get 'slug m))
                             (eglot-trx-docview-devdocs--docs))
                     '("python~3.13"))))
    (with-temp-buffer
      (should-not (eglot-trx-docview-devdocs--docs)))))

(ert-deftest eglot-trx-docview-test-devdocs-lookup ()
  "Qualified names match suffixes; unqualified ones must be unique."
  (eglot-trx-docview-test--with-devdocs
    (with-temp-buffer
      (delay-mode-hooks (python-mode))
      (let ((docs (eglot-trx-docview-devdocs--docs)))
        (cl-flet ((lookup (&rest names)
                    (alist-get 'name (nth 1 (eglot-trx-docview-devdocs-lookup
                                             names docs)))))
          (should (equal (lookup "os.path.join") "os.path.join()"))
          (should (equal (lookup "path.join") "os.path.join()"))
          (should (equal (lookup "posixpath.join" "os.path.join")
                         "os.path.join()"))
          (should-not (lookup "join"))   ; os.path.join and str.join
          (should-not (lookup "split"))
          (should (equal (lookup "escape") "glob.escape()"))
          (should-not (lookup "nothing.here")))))))

(ert-deftest eglot-trx-docview-test-devdocs-python ()
  "A Python entry is shown narrowed to its definition."
  (eglot-trx-docview-test--with-devdocs
    (let ((text (eglot-trx-docview-test--devdocs
                 #'python-mode '("os.path.join" "join"))))
      (should (string-prefix-p "os.path.join()  (Python 3.14)" text))
      (should (string-search "os.path.join(path, /, *paths)" text))
      (should (string-search "Join one or more path segments" text))
      (should-not (string-search "Split the pathname" text))
      (should-not (string-search "Return True" text)))
    (should-not (eglot-trx-docview-test--devdocs #'python-mode '("nothing")))))

(ert-deftest eglot-trx-docview-test-devdocs-rust ()
  "Rust entries: a method, and an item's page top."
  (eglot-trx-docview-test--with-devdocs
    (let ((text (eglot-trx-docview-test--devdocs
                 #'prog-mode '("HashMap::new"))))
      ;; prog-mode has no documents.
      (should-not text))
    (let ((eglot-trx-docview-devdocs-alist '((prog-mode "\\`rust\\'"))))
      (let ((text (eglot-trx-docview-test--devdocs
                   #'prog-mode '("std::collections::hash::map::HashMap::new"
                                 "HashMap::new"))))
        (should (string-prefix-p "std::collections::hash_map::HashMap::new"
                                 text))
        (should (string-search "pub fn new() -> HashMap<K, V>" text))
        (should (string-search "Creates an empty HashMap." text))
        (should-not (string-search "Inserts" text))
        (should-not (string-search "Source" text))
        (should-not (string-search "1.0.0" text)))
      (let ((text (eglot-trx-docview-test--devdocs #'prog-mode '("HashMap"))))
        (should (string-search "Struct HashMap" text))
        (should (string-search "quadratic probing" text))
        (should-not (string-search "Implementations" text))
        (should-not (string-search "Creates an empty" text)))
      ;; Two entries end with "new": not unique.
      (should-not (eglot-trx-docview-test--devdocs #'prog-mode '("new"))))))

;;;; Rust

(ert-deftest eglot-trx-docview-test-rust-url ()
  "Documentation URLs are parsed into crates and names."
  (let ((parsed (eglot-trx-docview-rust-parse-url
                 "https://doc.rust-lang.org/stable/std/collections/hash/map/struct.HashMap.html#method.new")))
    (should (equal (plist-get parsed :crate) "std"))
    (should-not (plist-get parsed :version))
    (should (equal (plist-get parsed :kind) "struct"))
    (should (equal (eglot-trx-docview-rust-names parsed)
                   '("std::collections::hash::map::HashMap::new"
                     "HashMap::new" "HashMap"))))
  (let ((parsed (eglot-trx-docview-rust-parse-url
                 "https://docs.rs/serde_core/1.0.230/serde_core/ser/trait.Serialize.html")))
    (should (equal (plist-get parsed :crate) "serde_core"))
    (should (equal (plist-get parsed :version) "1.0.230"))
    (should (equal (eglot-trx-docview-rust-names parsed)
                   '("serde_core::ser::Serialize" "Serialize"))))
  (should (equal (eglot-trx-docview-rust-names
                  (eglot-trx-docview-rust-parse-url
                   "https://doc.rust-lang.org/stable/std/collections/index.html"))
                 '("std::collections")))
  (should-not (eglot-trx-docview-rust-parse-url "https://example.com/x.html"))
  ;; Added to a subject.
  (let ((subject (eglot-trx-docview-rust--add
                  (list :names '("new"))
                  '(:web "https://doc.rust-lang.org/stable/std/vec/struct.Vec.html#method.new"
                    :local nil))))
    (should (equal (plist-get subject :crate) "std"))
    (should (equal (plist-get subject :names)
                   '("std::vec::Vec::new" "Vec::new" "Vec" "new")))))

(ert-deftest eglot-trx-docview-test-rust-redirect ()
  "rustdoc redirection pages are followed, keeping the fragment."
  (should (equal (eglot-trx-docview-rust--redirect
                  "<meta http-equiv=\"refresh\" content=\"0;URL=../../../../std/x/struct.A.html\">"
                  "https://doc.rust-lang.org/stable/std/x/y/z/struct.A.html#method.new")
                 "https://doc.rust-lang.org/stable/std/x/struct.A.html#method.new"))
  (should-not (eglot-trx-docview-rust--redirect "<p>no</p>" "https://x/y.html")))

(defun eglot-trx-docview-test--docs-rs (docs)
  "Return the rendered `docs-rs' section for externalDocs DOCS."
  (let (result)
    (eglot-trx-docview-rust--request (list :external-docs docs)
                                     (lambda (status payload)
                                       (setq result (cons status payload))))
    (eglot-trx-docview-test--settle (lambda () result))
    (should (eq (car result) 'ok))
    (and (cdr result)
         (substring-no-properties
          (let ((eglot-trx-docview-fill-width 70))
            (eglot-trx-docview-rust--render (cdr result)))))))

(ert-deftest eglot-trx-docview-test-docs-rs ()
  "The `docs-rs' source reads local pages, following redirections."
  (let* ((dir (expand-file-name "rustdoc/demo" eglot-trx-docview-test--fixtures))
         (redirect (concat "file://" dir "/inner/struct.Thing.html"))
         (web "https://docs.rs/demo/1.0.0/demo/struct.Thing.html")
         (eglot-trx-docview-network nil)
         (eglot-trx-docview--cache (eglot-trx-cache-memory-create)))
    (let ((text (eglot-trx-docview-test--docs-rs
                 (list :web (concat web "#method.new")
                       :local (concat redirect "#method.new")))))
      (should (string-prefix-p "local documentation" text))
      (should (string-search "pub fn new() -> Thing" text))
      (should (string-search "Makes a new thing." text))
      (should-not (string-search "Frobs" text))
      (should-not (string-search "Source" text)))
    (let ((text (eglot-trx-docview-test--docs-rs
                 (list :web web :local redirect))))
      (should (string-search "Struct Thing" text))
      (should (string-search "pub struct Thing" text))
      (should (string-search "A thing that does things." text))
      (should (string-search "let t = Thing::new();" text))
      (should-not (string-search "Copy item path" text))
      (should-not (string-search "Expand description" text))
      (should-not (string-search "Makes a new" text)))
    ;; The local copy missing, the web is needed.
    (should-not (eglot-trx-docview-test--docs-rs
                 (list :web web :local "file:///nonexistent/struct.Thing.html")))
    (let ((eglot-trx-docview-rust-prefer-local nil))
      (should-not (eglot-trx-docview-test--docs-rs
                   (list :web web :local redirect))))
    (should-not (eglot-trx-docview-test--docs-rs nil))))

;;;; Java

(defconst eglot-trx-docview-test--jdt-maven
  (concat "jdt://contents/commons-lang3-3.17.0.jar/org.apache.commons.lang3/StringUtils.java"
          "?=demo-demo/%5C/home%5C/u%5C/.m2%5C/repository%5C/org%5C/apache%5C/commons"
          "%5C/commons-lang3%5C/3.17.0%5C/commons-lang3-3.17.0.jar=/maven.pomderived=/true"
          "=/=/javadoc_location=/jar:file:%5C/home%5C/u%5C/.m2%5C/repository%5C/org%5C/apache"
          "%5C/commons%5C/commons-lang3%5C/3.17.0%5C/commons-lang3-3.17.0-javadoc.jar%5C!%5C/"
          "=/=/maven.groupId=/org.apache.commons=/=/maven.artifactId=/commons-lang3"
          "=/=/maven.version=/3.17.0=/=/maven.scope=/compile=/=/maven.pomderived=/true"
          "=/%3Corg.apache.commons.lang3%28StringUtils.class")
  "A jdt:// URI of jdtls for a class of a Maven dependency.")

(defconst eglot-trx-docview-test--jdt-jdk
  (concat "jdt://contents/java.base/java.lang/String.java?=demo-demo/%5C/opt%5C/jdk"
          "%5C/lib%5C/jrt-fs.jar%60java.base=/javadoc_location=/https:%5C/%5C/docs.oracle.com"
          "%5C/en%5C/java%5C/javase%5C/17%5C/docs%5C/api%5C/=/=/maven.pomderived=/true"
          "=/%3Cjava.lang%28String.class")
  "A jdt:// URI of jdtls for a JDK class.")

(ert-deftest eglot-trx-docview-test-java-uri ()
  "jdt:// URIs give the class, the jar, coordinates and javadoc location."
  (let ((parsed (eglot-trx-docview-java-parse-uri eglot-trx-docview-test--jdt-maven)))
    (should (equal (plist-get parsed :package) "org.apache.commons.lang3"))
    (should (equal (plist-get parsed :class) "StringUtils"))
    (should-not (plist-get parsed :module))
    (should (equal (plist-get parsed :jar)
                   "/home/u/.m2/repository/org/apache/commons/commons-lang3/3.17.0/commons-lang3-3.17.0.jar"))
    (should (equal (plist-get parsed :javadoc-location)
                   "jar:file:/home/u/.m2/repository/org/apache/commons/commons-lang3/3.17.0/commons-lang3-3.17.0-javadoc.jar!/"))
    (should (equal (list (plist-get parsed :group) (plist-get parsed :artifact)
                         (plist-get parsed :version))
                   '("org.apache.commons" "commons-lang3" "3.17.0"))))
  (let ((parsed (eglot-trx-docview-java-parse-uri eglot-trx-docview-test--jdt-jdk)))
    (should (equal (plist-get parsed :module) "java.base"))
    (should (equal (plist-get parsed :jar) "/opt/jdk/lib/jrt-fs.jar"))
    (should-not (plist-get parsed :group))
    (should (equal (eglot-trx-docview-java-web-url
                    (append '(:class "String") parsed))
                   "https://docs.oracle.com/en/java/javase/17/docs/api/java.base/java/lang/String.html")))
  ;; Without Maven attributes, coordinates come from the jar's path.
  (should (equal (eglot-trx-docview-java--coordinates-from-path
                  "/h/.gradle/caches/modules-2/files-2.1/com.google.guava/guava/33.0.0-jre/abc123/guava-33.0.0-jre.jar")
                 '("com.google.guava" "guava" "33.0.0-jre")))
  (should (equal (eglot-trx-docview-java--coordinates-from-path
                  "/h/.m2/repository/com/google/guava/guava/33.0.0-jre/guava-33.0.0-jre.jar")
                 '("com.google.guava" "guava" "33.0.0-jre")))
  (should-not (eglot-trx-docview-java--coordinates-from-path "/opt/lib/x.jar"))
  (should-not (eglot-trx-docview-java-parse-uri "file:///tmp/A.java")))

(ert-deftest eglot-trx-docview-test-java-signature ()
  "jdtls hover signatures give the class, member and parameter types."
  (should (equal (eglot-trx-docview-java-parse-signature
                  "String java.lang.String.toUpperCase(Locale locale)" "java.lang")
                 '(:kind method :class "String" :member "toUpperCase"
                   :params ("Locale"))))
  (should (equal (eglot-trx-docview-java-parse-signature
                  "<K, V> Map<K, V> java.util.Map.of(K k1, V v1)" "java.util")
                 '(:kind method :class "Map" :member "of" :params ("K" "V"))))
  (should (equal (eglot-trx-docview-java-parse-signature
                  "void p.Outer.Inner.run(Map<String, List<X>> m, int[] a, String... rest) throws IOException"
                  "p")
                 '(:kind method :class "Outer.Inner" :member "run"
                   :params ("Map" "int[]" "String[]"))))
  (should (equal (eglot-trx-docview-java-parse-signature
                  "demo.Thing.Thing(int n)" "demo")
                 '(:kind method :class "Thing" :member "<init>" :params ("int"))))
  (should (equal (eglot-trx-docview-java-parse-signature
                  "java.util.Map<K, V>.Entry<K, V>" "java.util")
                 '(:kind type :class "Map.Entry")))
  (should (equal (eglot-trx-docview-java-parse-signature "java.util.List<String>" "java.util")
                 '(:kind type :class "List")))
  (should (equal (eglot-trx-docview-java-parse-signature "Thing" "")
                 '(:kind type :class "Thing")))
  (should (equal (eglot-trx-docview-java-parse-signature "Locale ROOT" "java.util")
                 '(:kind field :member "ROOT")))
  ;; Not from this package: nothing.
  (should-not (eglot-trx-docview-java-parse-signature "String a.B.c()" "x.y"))
  (should (equal (eglot-trx-docview-java--simple-type "java.util.Map.Entry<K, V>")
                 "Entry"))
  (should (equal (eglot-trx-docview-java--simple-type "char:A") "char[]")))

(ert-deftest eglot-trx-docview-test-java-describe ()
  "The subject gets :javadoc and names from the definition and hover."
  (let* ((hover '(:contents [(:language "java"
                              :value "String org.apache.commons.lang3.StringUtils.capitalize(String str)")
                             "Capitalizes a String."]))
         (javadoc (eglot-trx-docview-java-describe
                   (list (list :uri eglot-trx-docview-test--jdt-maven)) hover)))
    (should (equal (plist-get javadoc :class) "StringUtils"))
    (should (equal (plist-get javadoc :member) "capitalize"))
    (should (equal (plist-get javadoc :params) '("String")))
    (should (equal (plist-get javadoc :group) "org.apache.commons"))
    (should (equal (eglot-trx-docview-java-names javadoc)
                   '("StringUtils.capitalize" "StringUtils")))
    (should (equal (eglot-trx-docview-java-web-url javadoc)
                   "https://javadoc.io/static/org.apache.commons/commons-lang3/3.17.0/org/apache/commons/lang3/StringUtils.html")))
  ;; A field: the class is the definition's.
  (let ((javadoc (eglot-trx-docview-java-describe
                  (list (list :uri eglot-trx-docview-test--jdt-jdk))
                  '(:contents [(:language "java" :value "Comparator<String> CASE_INSENSITIVE_ORDER")]))))
    (should (equal (plist-get javadoc :class) "String"))
    (should (equal (plist-get javadoc :member) "CASE_INSENSITIVE_ORDER"))
    (should (eq (plist-get javadoc :kind) 'field)))
  ;; A class of the project: the package is read from the file.
  (let* ((dir (make-temp-file "eglot-trx-javadoc" t))
         (file (expand-file-name "src/demo/Thing.java" dir)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (with-temp-file file
            (insert "/* demo */\npackage demo;\n\npublic class Thing {}\n"))
          (let ((javadoc (eglot-trx-docview-java-describe
                          (list (list :uri (eglot-path-to-uri file)))
                          '(:contents [(:language "java" :value "demo.Thing")]))))
            (should (equal (plist-get javadoc :package) "demo"))
            (should (equal (plist-get javadoc :class) "Thing"))
            (should (equal (plist-get javadoc :file) file))
            (should-not (plist-get javadoc :member))
            (should-not (eglot-trx-docview-java-web-url javadoc))))
      (delete-directory dir t)))
  (should-not (eglot-trx-docview-java-describe
               '((:uri "file:///tmp/a.py")) '(:contents "x"))))

(defun eglot-trx-docview-test--javadoc-page (layout)
  "Return the DOM of the Thing page in the javadoc fixture LAYOUT."
  (eglot-trx-docview-parse-html
   (with-temp-buffer
     (insert-file-contents
      (expand-file-name (format "javadoc/%s/demo/Thing.html" layout)
                        eglot-trx-docview-test--fixtures))
     (buffer-string))))

(defun eglot-trx-docview-test--javadoc-text (layout &rest javadoc)
  "Return the text documenting JAVADOC in the fixture LAYOUT, or nil."
  (when-let* ((found (eglot-trx-docview-java-extract
                      (eglot-trx-docview-test--javadoc-page layout)
                      (append javadoc '(:package "demo" :class "Thing")))))
    (let ((eglot-trx-docview-fill-width 70))
      (substring-no-properties
       (eglot-trx-docview-render-html (eglot-trx-docview-prune (cdr found)))))))

(ert-deftest eglot-trx-docview-test-java-extract ()
  "Members and classes are found in pages of each javadoc layout."
  (dolist (layout '("modern" "legacy" "jdk8"))
    (let ((text (eglot-trx-docview-test--javadoc-text layout)))
      (should (string-search "Class Thing" text))
      (should (string-search "A thing that does things." text))
      (should-not (string-search "Overview" text))
      (should-not (string-search "Frobs" text)))
    (let ((text (eglot-trx-docview-test--javadoc-text
                 layout :kind 'method :member "frob" :params '("String"))))
      (should (string-search "Frobs a string." text))
      (should-not (string-search "A thing" text))
      (should-not (string-search "Frobs a list" text)))
    (should-not (eglot-trx-docview-test--javadoc-text
                 layout :kind 'method :member "nothing" :params nil)))
  ;; Overloads: by parameter types, then by their number.
  (should (string-search "Frobs a list, n times."
                         (eglot-trx-docview-test--javadoc-text
                          "modern" :kind 'method :member "frob"
                          :params '("List" "int"))))
  (should (string-search "Frobs a list, n times."
                         (eglot-trx-docview-test--javadoc-text
                          "legacy" :kind 'method :member "frob"
                          :params '("T" "int"))))
  (should (string-search "Frobs anything."
                         (eglot-trx-docview-test--javadoc-text
                          "modern" :kind 'method :member "frob"
                          :params '("Object[]"))))
  (should (string-search "Frobs characters."
                         (eglot-trx-docview-test--javadoc-text
                          "jdk8" :kind 'method :member "frob"
                          :params '("char[]"))))
  ;; Constructors and fields.
  (should (string-search "Makes a thing of size n."
                         (eglot-trx-docview-test--javadoc-text
                          "modern" :kind 'method :member "<init>"
                          :params '("int"))))
  (should (string-search "The limit of frobbing."
                         (eglot-trx-docview-test--javadoc-text
                          "modern" :kind 'field :member "LIMIT")))
  ;; A local variable is not on the page.
  (should-not (eglot-trx-docview-test--javadoc-text
               "modern" :kind 'field :member "s")))

(defun eglot-trx-docview-test--javadoc (javadoc)
  "Return (STATUS . TEXT) of the `javadoc' section for JAVADOC."
  (let (result)
    (eglot-trx-docview-java--request (list :javadoc javadoc)
                                     (lambda (status payload)
                                       (setq result (cons status payload))))
    (eglot-trx-docview-test--settle (lambda () result))
    (cons (car result)
          (and (cdr result)
               (if (eq (car result) 'ok)
                   (substring-no-properties
                    (let ((eglot-trx-docview-fill-width 70))
                      (eglot-trx-docview-java--render (cdr result))))
                 (cdr result))))))

(ert-deftest eglot-trx-docview-test-javadoc ()
  "The `javadoc' source reads local pages and jars, then the web."
  (let* ((dir (file-name-as-directory (make-temp-file "eglot-trx-javadoc" t)))
         (modern (expand-file-name "javadoc/modern" eglot-trx-docview-test--fixtures))
         (eglot-trx-docview-network nil)
         (eglot-trx-docview--cache (eglot-trx-cache-memory-create))
         (eglot-trx-docview-java-javadoc-directory (expand-file-name "jars" dir))
         (frob '(:kind method :member "frob" :params ("String")
                 :package "demo" :class "Thing")))
    (unwind-protect
        (progn
          ;; JDK documentation.
          (let ((eglot-trx-docview-java-jdk-docs (list (expand-file-name "jdk" dir))))
            (copy-directory modern (expand-file-name "jdk/java.base" dir) nil t t)
            (let ((result (eglot-trx-docview-test--javadoc
                           (append frob '(:module "java.base")))))
              (should (eq (car result) 'ok))
              (should (string-prefix-p "local JDK documentation" (cdr result)))
              (should (string-search "Frobs a string." (cdr result))))
            ;; Not for a library's module.
            (should (equal (eglot-trx-docview-test--javadoc
                            (append frob '(:module "java.base" :group "g"
                                           :artifact "a" :version "1")))
                           '(ok))))
          ;; The project's documentation, for its classes.
          (let ((project (expand-file-name "project/" dir)))
            (make-directory (expand-file-name "src/demo" project) t)
            (with-temp-file (expand-file-name "pom.xml" project))
            (copy-directory modern (expand-file-name "target/reports/apidocs" project)
                            nil t t)
            (let ((result (eglot-trx-docview-test--javadoc
                           (append frob (list :file (expand-file-name
                                                     "src/demo/Thing.java" project))))))
              (should (string-prefix-p "project documentation" (cdr result)))
              (should (string-search "Frobs a string." (cdr result)))))
          ;; A -javadoc.jar, in the download directory.
          (when (executable-find "zip")
            (let ((jar (expand-file-name "jars/g.x/a-1-javadoc.jar" dir)))
              (make-directory (file-name-directory jar) t)
              (let ((default-directory (file-name-as-directory modern)))
                (should (eql 0 (call-process "zip" nil nil nil "-q" "-r" jar "demo"))))
              (let ((result (eglot-trx-docview-test--javadoc
                             (append frob '(:group "g.x" :artifact "a" :version "1")))))
                (should (string-prefix-p "a-1-javadoc.jar" (cdr result)))
                (should (string-search "Frobs a string." (cdr result))))
              ;; A class the jar does not have, and no network: nothing.
              (should (equal (eglot-trx-docview-test--javadoc
                              '(:package "demo" :class "Other"
                                :group "g.x" :artifact "a" :version "1"))
                             '(ok)))))
          ;; The web, from the cache.
          (let ((url "https://javadoc.io/static/g.y/b/2/demo/Thing.html"))
            (should (equal (eglot-trx-docview-test--javadoc
                            (append frob '(:group "g.y" :artifact "b" :version "2")))
                           '(ok)))
            (eglot-trx-cache-put eglot-trx-docview--cache url
                                 (cons 'ok (with-temp-buffer
                                             (insert-file-contents
                                              (expand-file-name "demo/Thing.html" modern))
                                             (buffer-string)))
                                 60)
            (let ((result (eglot-trx-docview-test--javadoc
                           (append frob '(:group "g.y" :artifact "b" :version "2")))))
              (should (string-prefix-p "javadoc.io" (cdr result)))
              (should (string-search "Frobs a string." (cdr result)))))
          (should (equal (eglot-trx-docview-test--javadoc nil) '(ok))))
      (delete-directory dir t))))

(ert-deftest eglot-trx-docview-test-javadoc-download ()
  "Downloading -javadoc.jar files uses Maven if it can."
  (let (commands downloads)
    (cl-letf (((symbol-function 'eglot-trx-docview-java--at-point)
               (lambda () '(:group "g.x" :artifact "a" :version "1")))
              ((symbol-function 'compilation-start)
               (lambda (command &rest _) (push command commands)))
              ((symbol-function 'eglot-trx-docview-java--download)
               (lambda (url file) (push (cons url file) downloads))))
      (let ((eglot-trx-docview-java-maven-program "sh"))
        (eglot-trx-docview-java-download-javadoc)
        (should (string-match-p
                 "sh dependency:get -Dtransitive=false -Dartifact=g\\.x:a:1:jar:javadoc\\'"
                 (pop commands)))
        (let* ((dir (make-temp-file "eglot-trx-javadoc" t))
               (default-directory (file-name-as-directory dir)))
          (unwind-protect
              (progn
                (with-temp-file (expand-file-name "pom.xml" dir))
                (eglot-trx-docview-java-download-javadoc t)
                (should (string-match-p "sh dependency:resolve -Dclassifier=javadoc\\'"
                                        (pop commands))))
            (delete-directory dir t))))
      (let ((eglot-trx-docview-java-maven-program "eglot-trx-no-such-program")
            (eglot-trx-docview-java-javadoc-directory "/tmp/jars/"))
        (eglot-trx-docview-java-download-javadoc)
        (should (equal downloads
                       '(("https://repo1.maven.org/maven2/g/x/a/1/a-1-javadoc.jar"
                          . "/tmp/jars/g.x/a-1-javadoc.jar"))))
        (should-error (eglot-trx-docview-java-download-javadoc t)
                      :type 'user-error)))))

;;;; Python

(ert-deftest eglot-trx-docview-test-python-names ()
  "Dotted names at point, with import aliases resolved."
  (with-temp-buffer
    (insert "import numpy as np\nfrom os import path\n"
            "from a.b import (c,\n    d as e)\n\n"
            "np.linalg.norm(x)\npath.join(y)\ne.f\n")
    (delay-mode-hooks (python-mode))
    (let ((aliases (eglot-trx-docview-python--imports)))
      (should (equal (cdr (assoc "np" aliases)) "numpy"))
      (should (equal (cdr (assoc "path" aliases)) "os.path"))
      (should (equal (cdr (assoc "c" aliases)) "a.b.c"))
      (should (equal (cdr (assoc "e" aliases)) "a.b.d"))
      (goto-char (point-min))
      (search-forward "norm")
      (should (equal (eglot-trx-docview-python--dotted-at-point)
                     "np.linalg.norm"))
      (should (equal (eglot-trx-docview-python--expand "np.linalg.norm" aliases)
                     "numpy.linalg.norm"))
      (should-not (eglot-trx-docview-python--expand "x.y" aliases))
      (search-forward "path.jo")
      (should (equal (eglot-trx-docview-python--dotted-at-point) "path.join"))
      (search-forward "e.f")
      (should (equal (eglot-trx-docview-python--dotted-at-point) "e.f")))))

(defmacro eglot-trx-docview-test--with-site (var &rest body)
  "Run BODY with VAR bound to a fake site-packages directory."
  (declare (indent 1) (debug t))
  `(let ((,var (expand-file-name "lib/python3.15/site-packages"
                                 (make-temp-file "eglot-trx-site" t))))
     (unwind-protect
         (progn
           (make-directory (expand-file-name "attr" ,var) t)
           (make-directory (expand-file-name "attrs-26.1.0.dist-info" ,var))
           (with-temp-file (expand-file-name "attrs-26.1.0.dist-info/METADATA"
                                             ,var)
             (insert "Metadata-Version: 2.4\nName: attrs\nVersion: 26.1.0\n"))
           (with-temp-file (expand-file-name "attrs-26.1.0.dist-info/RECORD"
                                             ,var)
             (insert "attr/__init__.py,sha256=x,1\nattr/_make.py,sha256=y,2\n"
                     "attrs/__init__.py,sha256=z,3\n"
                     "attrs-26.1.0.dist-info/METADATA,,\n"))
           (make-directory (expand-file-name "PyYAML-6.0.dist-info" ,var))
           (with-temp-file (expand-file-name "PyYAML-6.0.dist-info/top_level.txt"
                                             ,var)
             (insert "_yaml\nyaml\n"))
           ,@body)
       (delete-directory (file-name-parent-directory
                          (file-name-parent-directory
                           (file-name-parent-directory ,var)))
                         t))))

(ert-deftest eglot-trx-docview-test-python-distribution ()
  "Installed modules are mapped to their distributions."
  (eglot-trx-docview-test--with-site site
    (should (equal (eglot-trx-docview-python-split-site
                    (concat site "/attr/_make.py"))
                   (cons site "attr._make")))
    (should (equal (eglot-trx-docview-python-split-site
                    (concat site "/attr/__init__.pyi"))
                   (cons site "attr")))
    (should-not (eglot-trx-docview-python-split-site "/usr/lib/python3/os.py"))
    (should (equal (eglot-trx-docview-python-distribution site "attr")
                   '("attrs" . "26.1.0")))
    (should (equal (eglot-trx-docview-python-distribution site "attrs")
                   '("attrs" . "26.1.0")))
    (should (equal (eglot-trx-docview-python-distribution site "yaml")
                   '("PyYAML" . "6.0")))
    (should-not (eglot-trx-docview-python-distribution site "numpy"))
    ;; The subject function.
    (with-temp-buffer
      (insert "import attr\nattr.evolve(x)\n")
      (delay-mode-hooks (python-mode))
      (search-backward "evolve")
      (let (result)
        (eglot-trx-docview-python--subject
         (list :symbol "evolve" :names '("evolve")
               :definitions (list (list :uri (eglot-path-to-uri
                                              (concat site "/attr/_make.py")))))
         (lambda (s) (setq result s)))
        (should (equal (plist-get result :names)
                       '("attr.evolve" "attr._make.evolve" "evolve")))
        (should (equal (plist-get result :module) "attr._make"))
        (should (equal (plist-get result :distribution) "attrs"))
        (should (equal (plist-get result :distribution-version) "26.1.0"))))))

(ert-deftest eglot-trx-docview-test-pypi ()
  "The `pypi' source fetches the distribution's metadata and renders it."
  (let (url result)
    (cl-letf (((symbol-function 'eglot-trx-docview-fetch)
               (lambda (u done)
                 (setq url u)
                 (funcall done 'ok
                          (json-encode
                           '((info . ((name . "attrs") (version . "26.1.0")
                                      (summary . "Classes Without Boilerplate")
                                      (project_url . "https://pypi.org/project/attrs/")
                                      (project_urls . ((Documentation . "https://www.attrs.org/")))
                                      (description . "# attrs\n\nSome *text*.")
                                      (description_content_type . "text/markdown"))))))
                 nil)))
      (eglot-trx-docview-python--pypi-request
       '(:distribution "attrs" :distribution-version "26.1.0")
       (lambda (status payload) (setq result (cons status payload))))
      (should (equal url "https://pypi.org/pypi/attrs/26.1.0/json"))
      (should (eq (car result) 'ok))
      (let ((text (eglot-trx-docview-python--pypi-render (cdr result))))
        (should (string-prefix-p
                 "attrs 26.1.0 — Classes Without Boilerplate\nPyPI · Documentation"
                 (substring-no-properties text)))
        (should (equal (get-text-property (string-search "Documentation" text)
                                          'button-data text)
                       "https://www.attrs.org/"))
        (should (string-search "Some" text))
        (let ((eglot-trx-docview-pypi-description nil))
          (should-not (string-search
                       "Some" (eglot-trx-docview-python--pypi-render
                               (cdr result)))))))
    ;; No distribution: nothing.
    (setq result nil)
    (eglot-trx-docview-python--pypi-request
     '(:names ("x")) (lambda (status payload) (setq result (cons status payload))))
    (should (equal result '(ok)))))

(ert-deftest eglot-trx-docview-test-extension ()
  "The `docview' extension is registered and turns the mode on."
  (should (eglot-trx--extension 'docview t))
  (with-temp-buffer
    (funcall (eglot-trx-extension-enable (eglot-trx--extension 'docview)))
    (should eglot-trx-docview-mode)
    (funcall (eglot-trx-extension-disable (eglot-trx--extension 'docview)))
    (should-not eglot-trx-docview-mode)))

(provide 'eglot-trx-docview-test)
;;; eglot-trx-docview-test.el ends here
