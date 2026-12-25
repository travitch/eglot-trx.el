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
(require 'cc-mode)

(defvar devdocs-data-dir)
(defvar devdocs-current-docs)

(defconst eglot-trx-docview-test--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the test fixtures.")

;; The sandbox has tests of its own; these run without its program.
(setq eglot-trx-sandbox-backend 'none)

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

(ert-deftest eglot-trx-docview-test-unsent-changes ()
  "While Eglot holds back changes, requests wait as long as it does."
  (eglot-trx-docview-test--with-buffer "alpha beta\n\ngamma\n"
    (eglot-trx-docview-display)
    (should (eglot-trx-docview-test--settle))
    (let ((requests eglot-trx-docview-test--requests)
          (eglot-send-changes-idle-time 0.4)
          (start nil))
      (cl-letf (((symbol-function 'eglot-managed-p) #'always))
        (cl-flet ((edit (string)
                    (insert string)
                    (setq eglot--recent-changes '(change))
                    (setq start (float-time))
                    (run-hooks 'post-command-hook)))
          (goto-char (point-min))
          (edit "x")
          (sleep-for 0.2)
          (should (= requests eglot-trx-docview-test--requests))
          ;; Neither shown as outdated.
          (should-not (string-search "updating" (eglot-trx-docview-test--text)))
          ;; Typing on, where there is no symbol, postpones them.
          (goto-char (point-max))
          (edit "\n\n")
          (sleep-for 0.3)
          (should (= requests eglot-trx-docview-test--requests))
          (should (eglot-trx-docview-test--settle))
          (should (>= (- (float-time) start) 0.4))
          (should (= (1+ requests) eglot-trx-docview-test--requests))
          ;; Without pending requests, that asks nothing.
          (edit "\n")
          (should-not (cl-some #'eglot-trx-docview--section-timer
                               (eglot-trx-docview--view-sections
                                eglot-trx-docview--following)))
          ;; Once the changes are sent, moving does not wait.
          (setq eglot--recent-changes nil
                start (float-time))
          (eglot-trx-docview-test--move "beta")
          (should (eglot-trx-docview-test--settle))
          (should (< (- (float-time) start) 0.4)))))))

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
    (cl-letf (((symbol-function 'eglot-trx-download)
               (lambda (_ done &rest _) (funcall done 'error "No network") #'ignore)))
      (eglot-trx-docview-fetch "https://x.test/s"
                               (lambda (s d) (setq result (cons s d)))))
    (should (equal result '(error . "No network")))
    (should (= 0 (hash-table-count eglot-trx-docview--inflight)))
    (should (equal (eglot-trx-cache-get eglot-trx-docview--cache
                                        "https://x.test/s")
                   '(error . "No network")))
    ;; What the user can do something about is not remembered.
    (cl-letf (((symbol-function 'eglot-trx-download)
               (lambda (_ done &rest _) (funcall done 'refused "No curl") #'ignore)))
      (eglot-trx-docview-fetch "https://x.test/t"
                               (lambda (s d) (setq result (cons s d)))))
    (should (equal result '(error . "No curl")))
    (should-not (eglot-trx-cache-get eglot-trx-docview--cache
                                     "https://x.test/t"))
    ;; Bodies are decoded.
    (cl-letf (((symbol-function 'eglot-trx-download)
               (lambda (_ done &rest _) (funcall done 'ok "caf\303\251") #'ignore)))
      (eglot-trx-docview-fetch "https://x.test/u"
                               (lambda (s d) (setq result (cons s d)))))
    (should (equal result '(ok . "caf\u00e9")))))

(defun eglot-trx-docview-test--render (dom)
  "Render DOM as plain text."
  (substring-no-properties
   (let ((eglot-trx-docview-fill-width 70))
     (eglot-trx-docview-render-html dom))))

(ert-deftest eglot-trx-docview-test-fontify ()
  "Code is fontified in one buffer per mode, and the results cached."
  (let ((eglot-trx-docview--fontified (make-hash-table :test #'equal))
        (eglot-trx-docview--fontify-buffers nil)
        (modes 0))
    (cl-flet ((fresh (code)
                (with-temp-buffer
                  (insert code)
                  (delay-mode-hooks (emacs-lisp-mode))
                  (font-lock-ensure)
                  (buffer-string)))
              (counting-mode ()
                (cl-incf modes)
                (emacs-lisp-mode)))
      (unwind-protect
          (let* ((a "(defun f () \"doc\" 1)")
                 (b "(let ((x 1)) ;; note\n  x)")
                 (fa (eglot-trx-docview--fontify a #'counting-mode)))
            (should (equal-including-properties fa (fresh a)))
            (should (eq fa (eglot-trx-docview--fontify a #'counting-mode)))
            (should (equal-including-properties
                     (eglot-trx-docview--fontify b #'counting-mode) (fresh b)))
            (should (= modes 1))
            ;; A mode that fails gives nil, also from the cache.
            (should-not (eglot-trx-docview--fontify a #'error))
            (should-not (eglot-trx-docview--fontify a #'error))
            ;; The cache is bounded.
            (dotimes (i (1+ eglot-trx-docview--fontified-max))
              (eglot-trx-docview--fontify (format "%d" i) #'counting-mode))
            (should (<= (hash-table-count eglot-trx-docview--fontified)
                        eglot-trx-docview--fontified-max)))
        (pcase-dolist (`(,_ . ,buffer) eglot-trx-docview--fontify-buffers)
          (kill-buffer buffer))))))

(defun eglot-trx-docview-test--parse (html)
  "Return the DOM of the string HTML."
  (let (result)
    (eglot-trx-docview-parse-html
     html nil #'identity
     (lambda (status dom) (setq result (cons status dom))))
    (eglot-trx-docview-test--settle (lambda () result))
    (should (eq (car result) 'ok))
    (cdr result)))

(ert-deftest eglot-trx-docview-test-anchor-block ()
  "The block documenting an anchor, for the usual page structures."
  (let ((dom (eglot-trx-docview-test--parse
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

(ert-deftest eglot-trx-docview-test-devdocs-shown ()
  "The page of the entry shown is not read again."
  (eglot-trx-docview-test--with-devdocs
    (with-temp-buffer
      (delay-mode-hooks (python-mode))
      (let ((reads 0)
            (page (symbol-function 'eglot-trx-docview-devdocs--page))
            result)
        (cl-letf (((symbol-function 'eglot-trx-docview-devdocs--page)
                   (lambda (&rest args) (cl-incf reads) (apply page args))))
          (cl-flet ((request ()
                      (setq result nil)
                      (eglot-trx-docview-devdocs--request
                       (list :names '("os.path.join"))
                       (lambda (status payload)
                         (setq result (cons status payload))))
                      (eglot-trx-docview-test--settle (lambda () result))))
            (request)
            (should (plist-get (cdr result) :dom))
            (should (= reads 1))
            (let ((eglot-trx-docview-current-key
                   (eglot-trx-docview-devdocs--key (cdr result))))
              (request))
            (should (eq (car result) 'ok))
            (should (equal (alist-get 'name (plist-get (cdr result) :entry))
                           "os.path.join()"))
            (should-not (plist-get (cdr result) :dom))
            (should (= reads 1))
            ;; Another entry shown: read.
            (let ((eglot-trx-docview-current-key '("python~3.14" "other")))
              (request))
            (should (plist-get (cdr result) :dom))
            (should (= reads 2))))))))

(ert-deftest eglot-trx-docview-test-devdocs-preload ()
  "The indexes of a buffer's documents are read ahead of time, once."
  (eglot-trx-docview-test--with-devdocs
    (let ((eglot-trx-docview-devdocs--cache (make-hash-table :test #'equal))
          (eglot-trx-docview-devdocs--preload-buffers nil)
          (eglot-trx-docview-devdocs--preload-queue nil)
          (eglot-trx-docview-devdocs--preload-timer nil)
          (eglot-trx-docview-devdocs-preload-delay 3600)
          (docs nil))
      (unwind-protect
          (with-temp-buffer
            (delay-mode-hooks (python-mode))
            (eglot-trx-docview-mode 1)
            (should eglot-trx-docview-devdocs--preload-timer)
            (setq docs (eglot-trx-docview-devdocs--docs))
            (should-not (cl-some #'eglot-trx-docview-devdocs--index-loaded-p
                                 docs))
            ;; One index per idle period.
            (cancel-timer eglot-trx-docview-devdocs--preload-timer)
            (eglot-trx-docview-devdocs--preload-step)
            (should (eglot-trx-docview-devdocs--index-loaded-p (car docs)))
            (should-not (eglot-trx-docview-devdocs--index-loaded-p (cadr docs)))
            (should eglot-trx-docview-devdocs--preload-timer)
            (cancel-timer eglot-trx-docview-devdocs--preload-timer)
            (eglot-trx-docview-devdocs--preload-step)
            (should (cl-every #'eglot-trx-docview-devdocs--index-loaded-p docs))
            (should-not eglot-trx-docview-devdocs--preload-timer)
            ;; Loaded indexes are not read again.
            (eglot-trx-docview-mode -1)
            (eglot-trx-docview-mode 1)
            (cancel-timer eglot-trx-docview-devdocs--preload-timer)
            (let ((reads 0))
              (cl-letf (((symbol-function 'eglot-trx-docview-devdocs--index)
                         (lambda (_) (cl-incf reads))))
                (eglot-trx-docview-devdocs--preload-step))
              (should (= reads 0)))
            (should-not eglot-trx-docview-devdocs--preload-timer)
            (eglot-trx-docview-mode -1))
        (eglot-trx-docview-devdocs--preload-cancel)))))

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

;;;; C and C++

(ert-deftest eglot-trx-docview-test-c-names ()
  "clangd's symbol details give qualified names, which find C++ entries."
  (let ((subject (eglot-trx-docview-c--add
                  (list :names '("push_back"))
                  '((:name "push_back" :containerName "std::vector::"
                     :usr "c:@N@std@S@vector>#T#T@F@push_back#&1t0.0#")))))
    (should (equal (plist-get subject :names)
                   '("std::vector::push_back" "push_back")))
    (should (equal (length (plist-get subject :clangd-symbols)) 1))
    (eglot-trx-docview-test--with-devdocs
      (let ((text (eglot-trx-docview-test--devdocs
                   #'c++-mode (plist-get subject :names))))
        (should (string-search "Appends the given element value to the end \
of the vector" text)))
      ;; Unqualified, push_back is ambiguous.
      (should-not (eglot-trx-docview-test--devdocs #'c++-mode
                                                   '("push_back")))))
  ;; C functions have no container.
  (should (equal (plist-get (eglot-trx-docview-c--add
                             (list :names '("printf"))
                             '((:name "printf" :containerName nil)))
                            :names)
                 '("printf")))
  ;; A typedef and the type it names.
  (should (equal (plist-get (eglot-trx-docview-c--add
                             (list :names '("string"))
                             '((:name "basic_string" :containerName "std::")
                               (:name "string" :containerName "std::")))
                            :names)
                 '("std::basic_string" "std::string" "string"))))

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

(ert-deftest eglot-trx-docview-test-docs-rs-shown ()
  "A local rustdoc page shown, unchanged, is not read again."
  (let* ((dir (expand-file-name "rustdoc/demo" eglot-trx-docview-test--fixtures))
         (local (concat "file://" dir "/inner/struct.Thing.html#method.new"))
         (docs (list :web "https://docs.rs/demo/1.0.0/demo/struct.Thing.html"
                     :local local))
         (eglot-trx-docview-network nil)
         (eglot-trx-docview--cache (eglot-trx-cache-memory-create))
         (fetches 0)
         (fetch (symbol-function 'eglot-trx-docview-fetch))
         result)
    (cl-letf (((symbol-function 'eglot-trx-docview-fetch)
               (lambda (&rest args) (cl-incf fetches) (apply fetch args))))
      (eglot-trx-docview-rust--request
       (list :external-docs docs)
       (lambda (status payload) (setq result (cons status payload))))
      (eglot-trx-docview-test--settle (lambda () result))
      (should (plist-get (cdr result) :dom))
      (should (= fetches 2))            ; The redirection, and the page.
      (let ((eglot-trx-docview-current-key (plist-get (cdr result) :source)))
        (eglot-trx-docview-rust--request
         (list :external-docs docs)
         (lambda (status payload) (setq result (cons status payload)))))
      (should (= fetches 2))
      (should (eq (car result) 'ok))
      (should-not (plist-get (cdr result) :dom))
      (should (equal (plist-get (cdr result) :source)
                     (eglot-trx-docview-rust--source-key local))))))

;;;; Parsed pages

(ert-deftest eglot-trx-docview-test-prune ()
  "Widgets are removed in place, nested or not; the root is kept."
  (let ((dom (copy-tree '(div ((class . "src"))
                              "a"
                              (a ((class . "x srclink")) (b nil "no"))
                              (script nil "no")
                              (p nil "b" (button nil "no") (i nil "c")
                                 (span ((class . "since"))
                                       (span ((class . "src")) "no")))
                              (br nil)
                              "d"))))
    (should (eq (eglot-trx-docview-prune dom) dom))
    (should (equal dom '(div ((class . "src"))
                             "a" (p nil "b" (i nil "c")) (br nil) "d")))))

(ert-deftest eglot-trx-docview-test-remove-nodes-once ()
  "The predicate sees each element once, and none in removed ones."
  (let* ((seen nil)
         (dom (copy-tree '(div nil
                               (p nil (b nil "x") (i nil "y"))
                               (a nil (u nil "z"))
                               (a nil)
                               (h1 nil)))))
    (eglot-trx-docview-remove-nodes
     dom (lambda (n) (push (dom-tag n) seen) (eq (dom-tag n) 'a)))
    (should (equal dom '(div nil (p nil (b nil "x") (i nil "y")) (h1 nil))))
    (should (equal (sort seen :key #'symbol-name) '(a a b h1 i p)))))

(ert-deftest eglot-trx-docview-test-parse-cache ()
  "Parsed pages are cached by key until their HTML changes; copies are given."
  (let ((eglot-trx-docview--parsed nil)
        (pending nil))
    (cl-letf (((symbol-function 'eglot-trx-sandbox-parse-html)
               (lambda (html done)
                 (push (lambda () (funcall done 'ok `(p ((id . ,html)))))
                       pending)
                 #'ignore)))
      (cl-flet* ((request (html key &optional extract)
                   ;; Return a cell to be filled with the result.
                   (let ((cell (list nil)))
                     (push (eglot-trx-docview-parse-html
                            html key (or extract #'identity)
                            (lambda (&rest args) (setcar cell args)))
                           (cdr cell))
                     cell))
                 (answer () (mapc #'funcall pending) (setq pending nil)))
        (let ((a (request "one" "u")))
          (should-not (car a))
          (answer)
          (should (equal (car a) '(ok (p ((id . "one"))))))
          ;; The caller may modify its copy.
          (setcdr (cadr (car a)) nil))
        (let ((b (request (copy-sequence "one") "u")))
          (should-not pending)
          (should (equal (car b) '(ok (p ((id . "one")))))))
        ;; Changed HTML is parsed again.
        (let ((c (request "two" "u")))
          (should pending)
          (answer)
          (should (equal (car c) '(ok (p ((id . "two")))))))
        (should (= 1 (length eglot-trx-docview--parsed)))
        ;; Without a key, nothing is cached.
        (request "three" nil)
        (answer)
        (should (= 1 (length eglot-trx-docview--parsed)))
        ;; A cancelled request is not answered, but its page is kept.
        (let ((d (request "four" "v")))
          (funcall (cadr d))
          (answer)
          (should-not (car d))
          (should (assoc "v" eglot-trx-docview--parsed)))
        ;; Failing to extract is an error.
        (should (equal (car (request "four" "v" (lambda (_) (error "Oops"))))
                       '(error "Oops")))
        ;; The cache is bounded, the least recently used page going first.
        (dotimes (i (1+ eglot-trx-docview--parsed-max))
          (request "page" (format "k%d" i))
          (answer))
        (should (= eglot-trx-docview--parsed-max
                   (length eglot-trx-docview--parsed)))
        (should-not (assoc "u" eglot-trx-docview--parsed))
        (should (assoc (format "k%d" eglot-trx-docview--parsed-max)
                       eglot-trx-docview--parsed))))))

(ert-deftest eglot-trx-docview-test-then ()
  "Two asynchronous steps are cancelled together."
  (let (callback log)
    (cl-flet ((start ()
                (setq log nil)
                (eglot-trx-docview-then
                 (lambda (k) (setq callback k) (lambda () (push 'first log)))
                 (lambda (x) (push x log) (lambda () (push 'second log))))))
      (let ((cancel (start)))
        (funcall cancel)
        (funcall callback 1)
        (should (equal log '(first))))
      (let ((cancel (start)))
        (funcall callback 1)
        (funcall cancel)
        (should (equal log '(second first 1)))))))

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
  (eglot-trx-docview-test--parse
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
         (eglot-trx-docview-java--cache nil)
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

(defun eglot-trx-docview-test--jar-entry (jar entry)
  "Return what `eglot-trx-docview-java--jar-entry' gives for ENTRY of JAR."
  (let ((result 'pending))
    (should (functionp (eglot-trx-docview-java--jar-entry
                        jar entry
                        (lambda (status html)
                          (setq result (if (eq status 'ok) html
                                         (list status html)))))))
    (should (eglot-trx-docview-test--settle
             (lambda () (not (eq result 'pending)))))
    result))

(ert-deftest eglot-trx-docview-test-javadoc-jar-entry ()
  "Pages are extracted from jars asynchronously, also below a module."
  (skip-unless (and (executable-find "zip")
                    (executable-find eglot-trx-docview-java-unzip-program)))
  (let* ((dir (file-name-as-directory (make-temp-file "eglot-trx-jar" t)))
         (jar (expand-file-name "docs.jar" dir)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "java.base/demo" dir) t)
          (with-temp-file (expand-file-name "java.base/demo/Thing.html" dir)
            (insert "<p>caf\u00e9</p>"))
          (let ((default-directory dir))
            (should (eql 0 (call-process "zip" nil nil nil "-q" "-r" jar
                                         "java.base"))))
          (should (equal (eglot-trx-docview-test--jar-entry
                          jar "java.base/demo/Thing.html")
                         "<p>caf\u00e9</p>"))
          (should (equal (eglot-trx-docview-test--jar-entry jar "demo/Thing.html")
                         "<p>caf\u00e9</p>"))
          (should-not (eglot-trx-docview-test--jar-entry jar "demo/Other.html"))
          ;; Cancelled: the process is killed, and DONE is not called.
          (let* ((called nil)
                 (before (length (process-list)))
                 (cancel (eglot-trx-docview-java--jar-entry
                          jar "demo/Thing.html" (lambda (&rest _) (setq called t)))))
            (should (> (length (process-list)) before))
            (funcall cancel)
            (eglot-trx-docview-test--settle
             (lambda () (= (length (process-list)) before)))
            (should (= (length (process-list)) before))
            (should-not called)))
      (delete-directory dir t))))

(ert-deftest eglot-trx-docview-test-javadoc-unreadable-jar ()
  "Failing to read a jar is not taken for the page not being there."
  (let* ((eglot-trx-docview-java--cache nil)
         (eglot-trx-docview--cache (eglot-trx-cache-memory-create))
         (eglot-trx-docview-network nil)
         (web nil)
         (javadoc '(:kind type :package "demo" :class "Thing")))
    (cl-letf (((symbol-function 'eglot-trx-docview-java-local-pages)
               (lambda (_) '(("a" jar "/a.jar" "demo/Thing.html")
                             ("b" jar "/b.jar" "demo/Thing.html"))))
              ((symbol-function 'eglot-trx-docview-java-web-url)
               (lambda (_) web))
              ((symbol-function 'eglot-trx-docview-java--jar-entry)
               (lambda (jar _ done)
                 (if (equal jar "/a.jar")
                     (error "No sandbox")
                   (funcall done 'ok nil))
                 nil)))
      (should (equal (eglot-trx-docview-test--javadoc javadoc)
                     '(error . "No sandbox")))
      (should-not eglot-trx-docview-java--cache)
      ;; Nor is it hidden by there being nothing on the web.
      (setq web "https://x.test/Thing.html")
      (should (equal (eglot-trx-docview-test--javadoc javadoc)
                     '(error . "No sandbox"))))))

(ert-deftest eglot-trx-docview-test-javadoc-download-file ()
  "Jars are complete once they are there."
  (let* ((dir (make-temp-file "eglot-trx-test" t))
         (file (expand-file-name "g/a.jar" dir))
         (inhibit-message t)
         (result '(ok "\377\0\n")))
    (unwind-protect
        (cl-letf (((symbol-function 'eglot-trx-download)
                   (lambda (_ done &rest _)
                     (should-not (file-exists-p file))
                     (apply done result))))
          (eglot-trx-docview-java--download "https://x.test/a.jar" file)
          (should (equal (with-temp-buffer
                           (set-buffer-multibyte nil)
                           (insert-file-contents-literally file)
                           (buffer-string))
                         "\377\0\n"))
          (delete-file file)
          (setq result '(error "HTTP 404"))
          (eglot-trx-docview-java--download "https://x.test/a.jar" file)
          (should-not (directory-files (file-name-directory file) nil "a")))
      (delete-directory dir t))))

(ert-deftest eglot-trx-docview-test-javadoc-cache ()
  "Local Javadoc lookups are cached until the page changes."
  (let* ((dir (file-name-as-directory (make-temp-file "eglot-trx-javadoc" t)))
         (modern (expand-file-name "javadoc/modern" eglot-trx-docview-test--fixtures))
         (eglot-trx-docview-network nil)
         (eglot-trx-docview--cache (eglot-trx-cache-memory-create))
         (eglot-trx-docview-java--cache nil)
         (eglot-trx-docview-java-jdk-docs (list dir))
         (page (expand-file-name "demo/Thing.html" dir))
         (frob '(:kind method :member "frob" :params ("String")
                 :package "demo" :class "Thing" :module "java.base"))
         (parses 0)
         (parse (symbol-function 'eglot-trx-docview-parse-html)))
    (unwind-protect
        (cl-letf (((symbol-function 'eglot-trx-docview-parse-html)
                   (lambda (html &rest args)
                     (cl-incf parses) (apply parse html args))))
          (copy-directory modern dir nil t t)
          (let ((first (eglot-trx-docview-test--javadoc frob)))
            (should (string-search "Frobs a string." (cdr first)))
            (should (= parses 1))
            (should (equal (eglot-trx-docview-test--javadoc frob) first))
            (should (= parses 1))
            ;; Another member of the page is another lookup.
            (should (string-search
                     "Frobs a list, n times."
                     (cdr (eglot-trx-docview-test--javadoc
                           (append '(:params ("List" "int")) frob)))))
            (should (= parses 2))
            ;; A changed page is read again.
            (set-file-times page (time-add (current-time) 10))
            (should (equal (eglot-trx-docview-test--javadoc frob) first))
            (should (= parses 3)))
          ;; The cache is bounded.
          (dotimes (i (* 2 eglot-trx-docview-java--cache-size))
            (eglot-trx-docview-test--javadoc
             (append (list :member (format "m%d" i)) frob)))
          (should (= (length eglot-trx-docview-java--cache)
                     eglot-trx-docview-java--cache-size)))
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

(ert-deftest eglot-trx-docview-test-python-distribution-lazy ()
  "Only the dist-info files needed are read; the site is checked rarely."
  (eglot-trx-docview-test--with-site site
    (let ((eglot-trx-docview-python--dist-cache (make-hash-table :test #'equal))
          (records 0) (tops 0) (stats 0)
          (record (symbol-function 'eglot-trx-docview-python--record-tops))
          (top-level (symbol-function 'eglot-trx-docview-python--top-level))
          (attributes (symbol-function 'file-attributes)))
      (cl-letf (((symbol-function 'eglot-trx-docview-python--record-tops)
                 (lambda (dir) (cl-incf records) (funcall record dir)))
                ((symbol-function 'eglot-trx-docview-python--top-level)
                 (lambda (dir) (cl-incf tops) (funcall top-level dir)))
                ((symbol-function 'file-attributes)
                 (lambda (file &rest args)
                   (when (equal file site) (cl-incf stats))
                   (apply attributes file args))))
        ;; PyYAML has a top_level.txt: no RECORD is read.
        (should (equal (eglot-trx-docview-python-distribution site "yaml")
                       '("PyYAML" . "6.0")))
        (should (= records 0))
        ;; attrs is named like the module: read first.
        (should (equal (eglot-trx-docview-python-distribution site "attrs")
                       '("attrs" . "26.1.0")))
        (should (= records 1))
        (should (= tops 2))
        ;; Known now.
        (should (equal (eglot-trx-docview-python-distribution site "attr")
                       '("attrs" . "26.1.0")))
        (should-not (eglot-trx-docview-python-distribution site "numpy"))
        (should (= records 1))
        (should (= tops 2))
        (should (= stats 1))
        ;; A new installation is seen once the site is checked again.
        (make-directory (expand-file-name "numpy-3.0.dist-info" site))
        (with-temp-file (expand-file-name "numpy-3.0.dist-info/top_level.txt"
                                          site)
          (insert "numpy\n"))
        (set-file-times site (time-add (current-time) 10))
        (should-not (eglot-trx-docview-python-distribution site "numpy"))
        (let ((eglot-trx-docview-python-site-check-interval 0))
          (should (equal (eglot-trx-docview-python-distribution site "numpy")
                         '("numpy" . "3.0"))))
        (should (= stats 2))
        ;; Only numpy's dist-info was read.
        (should (= tops 3))
        (should (= records 1))))))

(ert-deftest eglot-trx-docview-test-pypi-description ()
  "Long descriptions are cut, and rendered descriptions remembered."
  (let ((eglot-trx-docview-python--descriptions nil)
        (eglot-trx-docview-pypi-description-max 10)
        (renders 0)
        (render (symbol-function 'eglot-trx-docview-render-markdown)))
    (cl-letf (((symbol-function 'eglot-trx-docview-render-markdown)
               (lambda (md) (cl-incf renders) (funcall render md))))
      (let* ((info '(:name "p" :version "1" :description "0123456789abcdef"
                     :description_content_type "text/markdown"))
             (text (substring-no-properties
                    (eglot-trx-docview-python--pypi-render info))))
        (should (string-search "0123456789" text))
        (should-not (string-search "abc" text))
        (should (string-search "cut at 10 of 16" text))
        (should (equal (substring-no-properties
                        (eglot-trx-docview-python--pypi-render info))
                       text))
        (should (= renders 1))
        (dotimes (i (1+ eglot-trx-docview-python--descriptions-max))
          (eglot-trx-docview-python--pypi-render
           (plist-put (copy-sequence info) :version (format "v%d" i))))
        (should (= (length eglot-trx-docview-python--descriptions)
                   eglot-trx-docview-python--descriptions-max))))))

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

;;;; JavaScript and TypeScript

(ert-deftest eglot-trx-docview-test-js-bindings ()
  "Imports and requires bind names to modules."
  (with-temp-buffer
    (insert "import * as fs from \"node:fs\";\n"
            "import { join as j, dirname } from 'path';\n"
            "import React, { useState as useS } from \"react\";\n"
            "import {\n  type Foo,\n  bar as baz,\n} from \"@org/pkg/sub\";\n"
            "import type { T } from \"./local.js\";\n"
            "const os = require(\"os\");\n"
            "const { readFile, stat: st } = require('fs/promises');\n"
            "let inspect = require(\"util\").inspect;\n"
            "import cp = require(\"child_process\");\n"
            "import \"side-effect\";\n\n"
            "fs.readFileSync(x);\nReact.useEffect();\nj(a);\nxs.map(f);\n")
    (delay-mode-hooks (js-mode))
    (let ((bindings (eglot-trx-docview-javascript-bindings)))
      (cl-flet ((b (name) (cdr (assoc name bindings))))
        (should (equal (b "fs") '("node:fs")))
        (should (equal (b "j") '("path" . "join")))
        (should (equal (b "dirname") '("path" . "dirname")))
        (should (equal (b "React") '("react")))
        (should (equal (b "useS") '("react" . "useState")))
        (should (equal (b "Foo") '("@org/pkg/sub" . "Foo")))
        (should (equal (b "baz") '("@org/pkg/sub" . "bar")))
        (should (equal (b "T") '("./local.js" . "T")))
        (should (equal (b "os") '("os")))
        (should (equal (b "readFile") '("fs/promises" . "readFile")))
        (should (equal (b "st") '("fs/promises" . "stat")))
        (should (equal (b "inspect") '("util" . "inspect")))
        (should (equal (b "cp") '("child_process"))))
      (goto-char (point-min))
      (search-forward "readFileSync(")
      (backward-char 3)
      (should (equal (eglot-trx-docview-javascript-dotted-at-point)
                     "fs.readFileSync"))
      (should (equal (eglot-trx-docview-javascript-resolve "fs.readFileSync"
                                                           bindings)
                     '("node:fs" . "readFileSync")))
      (should (equal (eglot-trx-docview-javascript-resolve "j" bindings)
                     '("path" . "join")))
      (should (equal (eglot-trx-docview-javascript-resolve "React.useEffect"
                                                           bindings)
                     '("react" . "useEffect")))
      (should-not (eglot-trx-docview-javascript-resolve "xs.map" bindings))
      (search-forward "xs.ma")
      (should (equal (eglot-trx-docview-javascript-dotted-at-point) "xs.map"))
      (goto-char (point-max))
      (should-not (eglot-trx-docview-javascript-dotted-at-point)))))

(ert-deftest eglot-trx-docview-test-js-packages ()
  "Module specifiers and node_modules paths name packages."
  (should (equal (eglot-trx-docview-javascript-node-module "node:fs") "fs"))
  (should (equal (eglot-trx-docview-javascript-node-module "fs/promises")
                 "fs/promises"))
  (should (equal (eglot-trx-docview-javascript-node-module "node:sqlite")
                 "sqlite"))
  (should-not (eglot-trx-docview-javascript-node-module "react"))
  (should (equal (eglot-trx-docview-javascript-package-name "lodash/fp")
                 "lodash"))
  (should (equal (eglot-trx-docview-javascript-package-name "@org/pkg/sub")
                 "@org/pkg"))
  (should-not (eglot-trx-docview-javascript-package-name "./shapes.js"))
  (should-not (eglot-trx-docview-javascript-package-name "node:path"))
  (should-not (eglot-trx-docview-javascript-package-name "path"))
  (should (equal (eglot-trx-docview-javascript-split-node-modules
                  "/p/node_modules/@org/pkg/dist/index.d.ts")
                 '("/p/node_modules/@org/pkg" "@org/pkg" . "dist/index.d.ts")))
  (should (equal (eglot-trx-docview-javascript-split-node-modules
                  (concat "/p/node_modules/.pnpm/react@19.0.0/node_modules/"
                          "react/index.js"))
                 '("/p/node_modules/.pnpm/react@19.0.0/node_modules/react"
                   "react" . "index.js")))
  (should-not (eglot-trx-docview-javascript-split-node-modules "/p/src/a.ts"))
  (should (equal (eglot-trx-docview-javascript-types-target "@types/lodash")
                 "lodash"))
  (should (equal (eglot-trx-docview-javascript-types-target "@types/babel__core")
                 "@babel/core"))
  (should-not (eglot-trx-docview-javascript-types-target "@types/node"))
  (should-not (eglot-trx-docview-javascript-types-target "lodash"))
  (should (equal (eglot-trx-docview-javascript-node-name "fs/promises")
                 "fsPromises"))
  (should (equal (eglot-trx-docview-javascript-node-name "path/posix")
                 "path.posix")))

(defconst eglot-trx-docview-test--lib-es5
  "/// <reference no-default-lib=\"true\"/>

declare function parseInt(string: string, radix?: number): number;

interface Math {
    /** Returns the larger of a set of numbers. {braces} in comments */
    max(...values: number[]): number;
}
declare var Math: Math;

interface Array<T> {
    map<U>(callbackfn: (value: T) => U, thisArg?: any): U[];
}

interface ArrayConstructor {
    isArray(arg: any): arg is any[];
}

interface ReadonlyArray<T> {
    at(index: number): T | undefined;
}

declare namespace Intl {
    interface DateTimeFormat {
        format(date?: Date | number): string;
    }
    var DateTimeFormat: DateTimeFormatConstructor;
}

interface PromiseConstructor {
    resolve(): Promise<void>;
}
"
  "A TypeScript lib file, in short.")

(defconst eglot-trx-docview-test--lib-dom
  "interface ParentNode extends Node {
    querySelector<E extends Element = Element>(selectors: string): E | null;
}

interface Document extends Node, ParentNode {
    readonly URL: string;
}
declare var Document: {
    prototype: Document;
    new(): Document;
};

declare var document: Document;
declare function fetch(input: RequestInfo | URL): Promise<Response>;
"
  "TypeScript's DOM lib file, in short.")

(defmacro eglot-trx-docview-test--with-lib (var &rest body)
  "Run BODY with VAR bound to a directory of fake TypeScript lib files."
  (declare (indent 1) (debug t))
  `(let ((,var (file-name-as-directory (make-temp-file "eglot-trx-lib" t))))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name "lib.es5.d.ts" ,var)
             (insert eglot-trx-docview-test--lib-es5))
           (with-temp-file (expand-file-name "lib.dom.d.ts" ,var)
             (insert eglot-trx-docview-test--lib-dom))
           ,@body)
       (delete-directory ,var t))))

(defun eglot-trx-docview-test--decl (file string)
  "Return the declaration in FILE at the first occurrence of STRING."
  (with-temp-buffer
    (insert-file-contents file)
    (search-forward string)
    (goto-char (match-beginning 0))
    (eglot-trx-docview-javascript-declaration
     file (1- (line-number-at-pos)) (current-column))))

(ert-deftest eglot-trx-docview-test-js-builtins ()
  "Declarations in TypeScript's lib files are named as built-ins."
  (eglot-trx-docview-test--with-lib dir
    (let ((es5 (expand-file-name "lib.es5.d.ts" dir))
          (dom (expand-file-name "lib.dom.d.ts" dir)))
      (should (eq (eglot-trx-docview-javascript-lib-kind
                   (eglot-path-to-uri es5))
                  'javascript))
      (should (eq (eglot-trx-docview-javascript-lib-kind
                   (eglot-path-to-uri dom))
                  'dom))
      (should (eq (eglot-trx-docview-javascript-lib-kind
                   "bundled:///libs/lib.es2015.promise.d.ts")
                  'javascript))
      ;; Not a lib file: no lib.es5.d.ts beside it.
      (should-not (eglot-trx-docview-javascript-lib-kind
                   "file:///p/src/lib.thing.d.ts"))
      (should-not (eglot-trx-docview-javascript-lib-kind
                   (eglot-path-to-uri (expand-file-name "index.d.ts" dir))))
      (cl-flet ((qualified (file string &optional receiver)
                  (let ((kind (if (equal file dom) 'dom 'javascript)))
                    (eglot-trx-docview-javascript-builtin
                     kind (eglot-trx-docview-test--decl file string) receiver))))
        (should (equal (eglot-trx-docview-test--decl es5 "map<U>")
                       '(("Array") . "map")))
        (should (equal (eglot-trx-docview-test--decl es5 "format(")
                       '(("Intl" "DateTimeFormat") . "format")))
        (let ((map (qualified es5 "map<U>")))
          (should (equal (plist-get map :qualified) "Array.prototype.map"))
          (should (equal (plist-get map :path) "Array/map"))
          (should (equal (eglot-trx-docview-javascript-mdn-url map)
                         (concat "https://developer.mozilla.org/en-US/docs/Web/"
                                 "JavaScript/Reference/Global_Objects/"
                                 "Array/map/index.json"))))
        (should (equal (plist-get (qualified es5 "isArray(") :qualified)
                       "Array.isArray"))
        (should (equal (plist-get (qualified es5 "at(") :qualified)
                       "Array.prototype.at"))
        (should (equal (plist-get (qualified es5 "max(") :qualified) "Math.max"))
        (should (equal (plist-get (qualified es5 "resolve(") :qualified)
                       "Promise.resolve"))
        (should (equal (plist-get (qualified es5 "parseInt") :path) "parseInt"))
        (let ((format (qualified es5 "format(")))
          (should (equal (plist-get format :qualified)
                         "Intl.DateTimeFormat.prototype.format"))
          (should (equal (plist-get format :path) "Intl/DateTimeFormat/format")))
        (should (equal (plist-get (qualified es5 "DateTimeFormat:") :qualified)
                       "Intl.DateTimeFormat"))
        ;; A mixin: the receiver's type, or the usual interface.
        (should (equal (plist-get (qualified dom "querySelector" "Document")
                                  :qualified)
                       "Document.querySelector"))
        (should (equal (plist-get (qualified dom "querySelector") :path)
                       "Element/querySelector"))
        (should (equal (eglot-trx-docview-javascript--receiver-type
                        dom "document")
                       "Document"))
        (should (equal (plist-get (qualified dom "URL") :qualified)
                       "Document.URL"))
        (should (equal (plist-get (qualified dom "fetch(") :path) "Window/fetch"))
        (should (equal (eglot-trx-docview-javascript-mdn-url
                        (qualified dom "fetch("))
                       "https://developer.mozilla.org/en-US/docs/Web/API/Window/fetch/index.json"))))))

(ert-deftest eglot-trx-docview-test-js-lib-buffers ()
  "Lib files are kept in a few buffers, read again when they change."
  (eglot-trx-docview-test--with-lib dir
    (let* ((eglot-trx-docview-javascript--lib-buffers nil)
           (es5 (expand-file-name "lib.es5.d.ts" dir))
           (dom (expand-file-name "lib.dom.d.ts" dir))
           (format (eglot-trx-docview-test--decl es5 "format(")))
      (unwind-protect
          (let ((buffer (eglot-trx-docview-javascript--lib-buffer es5)))
            (should (equal format '(("Intl" "DateTimeFormat") . "format")))
            (should (equal (eglot-trx-docview-test--decl es5 "format(") format))
            (should (eq (eglot-trx-docview-javascript--lib-buffer es5) buffer))
            (should (buffer-local-value 'buffer-read-only buffer))
            (should (equal (eglot-trx-docview-javascript--receiver-type
                            dom "document")
                           "Document"))
            (should-not (eglot-trx-docview-javascript--receiver-type
                         dom "window"))
            ;; Changed: the same position is in another declaration now.
            (with-temp-file es5
              (insert "interface String {\n"
                      (with-temp-buffer
                        (insert-file-contents es5)
                        (buffer-string))
                      "}\n"))
            (set-file-times es5 (time-add (current-time) 10))
            (should (equal (eglot-trx-docview-test--decl es5 "format(")
                           '(("String" "Intl" "DateTimeFormat") . "format")))
            (should (eq (eglot-trx-docview-javascript--lib-buffer es5) buffer))
            (with-temp-file dom
              (insert "declare var window: Window;\n"))
            (set-file-times dom (time-add (current-time) 10))
            (should (equal (eglot-trx-docview-javascript--receiver-type
                            dom "window")
                           "Window"))
            (should-not (eglot-trx-docview-javascript--receiver-type
                         dom "document"))
            ;; Only the latest few buffers are kept.
            (dotimes (i (1+ eglot-trx-docview-javascript--lib-buffers-max))
              (let ((file (expand-file-name (format "lib.x%d.d.ts" i) dir)))
                (with-temp-file file (insert "declare var x: X;\n"))
                (eglot-trx-docview-javascript--lib-buffer file)))
            (should (= (length eglot-trx-docview-javascript--lib-buffers)
                       eglot-trx-docview-javascript--lib-buffers-max))
            (should-not (buffer-live-p buffer))
            (should-not (eglot-trx-docview-javascript--lib-buffer
                         (expand-file-name "missing.d.ts" dir))))
        (mapc #'kill-buffer eglot-trx-docview-javascript--lib-buffers)))))

(ert-deftest eglot-trx-docview-test-js-hover-declaration ()
  "Hovers name the member when the lib file cannot be read."
  (should (equal (eglot-trx-docview-javascript-hover-declaration
                  "(method) Array<Map<string, number>>.map<U>(cb: (v: T) => U): U[]")
                 '(("Array") . "map")))
  (should (equal (eglot-trx-docview-javascript-hover-declaration
                  "```typescript\n(method) PromiseConstructor.resolve(): Promise<void>\n```")
                 '(("PromiseConstructor") . "resolve")))
  (should-not (eglot-trx-docview-javascript-hover-declaration
               "function readFileSync(path: string): Buffer")))

(defmacro eglot-trx-docview-test--with-node-modules (var &rest body)
  "Run BODY with VAR bound to a fake project with node_modules."
  (declare (indent 1) (debug t))
  `(let ((,var (file-name-as-directory
                (file-truename (make-temp-file "eglot-trx-npm" t)))))
     (unwind-protect
         (cl-flet ((file (name contents)
                     (let ((f (expand-file-name name ,var)))
                       (make-directory (file-name-directory f) t)
                       (with-temp-file f (insert contents)))))
           (file "node_modules/@org/pkg/package.json"
                 "{\"name\": \"@org/pkg\", \"version\": \"2.1.0\",
                   \"description\": \"An organization's package\",
                   \"repository\": {\"type\": \"git\",
                     \"url\": \"git+https://github.com/org/mono.git\",
                     \"directory\": \"packages/pkg\"},
                   \"license\": \"MIT\"}")
           (file "node_modules/@org/pkg/README.md" "# pkg\n\nDoes *things*.\n")
           (file "node_modules/@org/pkg/dist/index.d.ts"
                 "export declare function thing(): void;\n")
           (file "node_modules/legacy/package.json"
                 "{\"name\": \"legacy\", \"version\": \"0.3.0\"}")
           (file "node_modules/legacy/index.js" "exports.old = () => 1;\n")
           (file "node_modules/@types/legacy/package.json"
                 "{\"name\": \"@types/legacy\", \"version\": \"0.3.9\"}")
           (file "node_modules/@types/legacy/index.d.ts"
                 "export declare function old(): number;\n")
           (file "node_modules/@types/node/package.json"
                 "{\"name\": \"@types/node\", \"version\": \"22.15.3\"}")
           (file "node_modules/@types/node/fs.d.ts"
                 "declare module \"fs\" {\n    export function readFileSync(path: string): string;\n}\n")
           (file "node_modules/@types/node/process.d.ts"
                 "declare module \"process\" {\n    global {\n        namespace NodeJS {\n            interface Process {\n                cwd(): string;\n            }\n        }\n    }\n}\n")
           (file "src/main.ts" "")
           ,@body)
       (delete-directory ,var t))))

(defun eglot-trx-docview-test--js-subject (dir text search file line col)
  "Return the subject at SEARCH in TEXT, in DIR/src/main.ts.
The definition is in FILE of DIR at LINE and COL."
  (with-temp-buffer
    (setq default-directory (expand-file-name "src/" dir))
    (insert text)
    (delay-mode-hooks (js-mode))
    (goto-char (point-min))
    (search-forward search)
    (backward-char 1)
    (let (result)
      (eglot-trx-docview-javascript--subject
       (list :symbol (thing-at-point 'symbol t)
             :names (list (thing-at-point 'symbol t))
             :definitions
             (and file
                  (list (list :uri (eglot-path-to-uri (expand-file-name file dir))
                              :range `(:start (:line ,line :character ,col)
                                       :end (:line ,line :character ,col))))))
       (lambda (s) (setq result s)))
      result)))

(ert-deftest eglot-trx-docview-test-js-subject ()
  "The subject gets packages, Node.js modules and qualified names."
  (eglot-trx-docview-test--with-node-modules dir
    ;; A scoped package, its version and directory.
    (let ((s (eglot-trx-docview-test--js-subject
              dir "import { thing as t } from \"@org/pkg\";\nt();\n" "t("
              "node_modules/@org/pkg/dist/index.d.ts" 0 24)))
      (should (equal (plist-get s :npm-package) "@org/pkg"))
      (should (equal (plist-get s :npm-package-version) "2.1.0"))
      (should (equal (plist-get s :npm-package-directory)
                     (expand-file-name "node_modules/@org/pkg" dir)))
      (should (equal (plist-get s :names) '("@org/pkg.thing" "t"))))
    ;; @types/legacy describes legacy.
    (let ((s (eglot-trx-docview-test--js-subject
              dir "const legacy = require(\"legacy\");\nlegacy.old();\n" "old("
              "node_modules/@types/legacy/index.d.ts" 0 24)))
      (should (equal (plist-get s :npm-types-package) "@types/legacy"))
      (should (equal (plist-get s :npm-package) "legacy"))
      (should (equal (plist-get s :npm-package-version) "0.3.0"))
      (should (equal (plist-get s :names) '("legacy.old" "old"))))
    ;; Without definition, the import still names the package.
    (let ((s (eglot-trx-docview-test--js-subject
              dir "import legacy from \"legacy\";\nlegacy.old();\n" "old("
              nil nil nil)))
      (should (equal (plist-get s :npm-package) "legacy"))
      (should (equal (plist-get s :npm-package-version) "0.3.0")))
    ;; Node.js built-ins, through an alias or a global.
    (let ((s (eglot-trx-docview-test--js-subject
              dir "import * as nfs from \"node:fs\";\nnfs.readFileSync(p);\n"
              "readFileSync(" "node_modules/@types/node/fs.d.ts" 1 20)))
      (should (equal (plist-get s :node-module) "fs"))
      (should (equal (plist-get s :node-path) "readFileSync"))
      (should (equal (plist-get s :node-version) "22"))
      (should-not (plist-get s :npm-package))
      (should (equal (plist-get s :names)
                     '("fs.readFileSync" "nfs.readFileSync" "readFileSync"))))
    (let ((s (eglot-trx-docview-test--js-subject
              dir "process.cwd();\n" "cwd("
              "node_modules/@types/node/process.d.ts" 4 16)))
      (should (equal (plist-get s :node-module) "process"))
      (should (equal (plist-get s :node-path) "cwd"))
      (should (equal (car (plist-get s :names)) "process.cwd")))
    ;; A built-in module without @types/node.
    (let ((s (eglot-trx-docview-test--js-subject
              dir "import { join } from \"path\";\njoin(a);\n" "join("
              nil nil nil)))
      (should (equal (plist-get s :node-module) "path"))
      (should (equal (plist-get s :node-path) "join"))
      (should (equal (car (plist-get s :names)) "path.join"))))
  ;; A built-in.
  (eglot-trx-docview-test--with-lib dir
    (let ((s (eglot-trx-docview-test--js-subject
              dir "document.querySelector(\"a\");\n" "querySelector("
              "lib.dom.d.ts" 1 4)))
      (should (equal (plist-get (plist-get s :js-builtin) :qualified)
                     "Document.querySelector"))
      (should-not (plist-get s :npm-package))
      (should (equal (plist-get s :names)
                     '("Document.querySelector" "document.querySelector"
                       "querySelector")))))
  ;; Not a JavaScript buffer.
  (with-temp-buffer
    (let (result)
      (eglot-trx-docview-javascript--subject '(:names ("x"))
                                             (lambda (s) (setq result s)))
      (should (equal result '(:names ("x")))))))

(ert-deftest eglot-trx-docview-test-npm ()
  "The `npm' source reads installed packages, or asks the registry."
  (eglot-trx-docview-test--with-node-modules dir
    (let ((pkg (expand-file-name "node_modules/@org/pkg" dir))
          result)
      (eglot-trx-docview-javascript--npm-request
       (list :npm-package "@org/pkg" :npm-package-directory pkg)
       (lambda (status payload) (setq result (cons status payload))))
      (should (eq (car result) 'ok))
      (let ((text (eglot-trx-docview-javascript--npm-render (cdr result))))
        (should (string-prefix-p
                 (concat "@org/pkg 2.1.0 — An organization's package\n"
                         "npm · Repository  (MIT, installed)\n")
                 (substring-no-properties text)))
        (should (equal (get-text-property 0 'button-data
                                          (substring text (string-search
                                                           "Repository" text)))
                       "https://github.com/org/mono/tree/HEAD/packages/pkg"))
        (should (equal (get-text-property (string-search "npm" text)
                                          'button-data text)
                       "https://www.npmjs.com/package/@org/pkg/v/2.1.0"))
        (should (string-search "Does" text))
        (let ((eglot-trx-docview-npm-readme nil))
          (should-not (string-search
                       "Does" (eglot-trx-docview-javascript--npm-render
                               (eglot-trx-docview-javascript--local-package
                                pkg))))))))
  ;; Not installed: the registry.
  (let (url result)
    (cl-letf (((symbol-function 'eglot-trx-docview-fetch)
               (lambda (u done)
                 (setq url u)
                 (funcall done 'ok
                          (json-encode
                           '((name . "@babel/core") (version . "7.26.0")
                             (description . "Babel compiler core.")
                             (homepage . "https://babel.dev/docs/en/next/babel-core")
                             (repository . "github:babel/babel"))))
                 nil)))
      (eglot-trx-docview-javascript--npm-request
       '(:npm-package "@babel/core" :npm-package-version "7.26.0")
       (lambda (status payload) (setq result (cons status payload))))
      (should (equal url "https://registry.npmjs.org/@babel%2fcore/7.26.0"))
      (should (string-prefix-p
               (concat "@babel/core 7.26.0 — Babel compiler core.\n"
                       "npm · Homepage · Repository  (from the registry)")
               (substring-no-properties
                (eglot-trx-docview-javascript--npm-render (cdr result)))))
      (eglot-trx-docview-javascript--npm-request
       '(:npm-package "left-pad")
       #'ignore)
      (should (equal url "https://registry.npmjs.org/left-pad/latest"))))
  ;; No package: nothing.
  (let (result)
    (eglot-trx-docview-javascript--npm-request
     '(:names ("x")) (lambda (status payload) (setq result (cons status payload))))
    (should (equal result '(ok)))))

(ert-deftest eglot-trx-docview-test-npm-repository ()
  "Repository fields are turned into web pages."
  (dolist (case '(("github:user/repo" . "https://github.com/user/repo")
                  ("user/repo" . "https://github.com/user/repo")
                  ("gitlab:user/repo" . "https://gitlab.com/user/repo")
                  ("git+https://github.com/user/repo.git"
                   . "https://github.com/user/repo")
                  ("git://github.com/user/repo.git" . "https://github.com/user/repo")
                  ("git+ssh://git@github.com/user/repo.git"
                   . "https://github.com/user/repo")
                  ("git@github.com:user/repo.git" . "https://github.com/user/repo")
                  ("https://example.org/repo" . "https://example.org/repo")))
    (should (equal (eglot-trx-docview-javascript-repository-url (car case))
                   (cdr case))))
  (should-not (eglot-trx-docview-javascript-repository-url nil))
  (should (equal (eglot-trx-docview-javascript-repository-url
                  '(:type "git" :url "https://github.com/facebook/react.git"
                    :directory "packages/react"))
                 "https://github.com/facebook/react/tree/HEAD/packages/react")))

(defconst eglot-trx-docview-test--mdn-page
  '((doc . ((title . "Array.prototype.map()")
            (mdn_url . "/en-US/docs/Web/JavaScript/Reference/Global_Objects/Array/map")
            (body . [((type . "prose")
                      (value . ((id) (title) (isH3 . :json-false)
                                (content . "<p>The <strong><code>map()</code></strong> method creates a new array.</p>"))))
                     ((type . "prose")
                      (value . ((id . "try_it") (title . "Try it") (isH3 . :json-false)
                                (content . "<interactive-example></interactive-example>"))))
                     ((type . "prose")
                      (value . ((id . "syntax") (title . "Syntax") (isH3 . :json-false)
                                (content . "<div class=\"code-example\"><div class=\"example-header\"><span class=\"language-name\">js</span></div><pre class=\"brush: js notranslate\"><code>map(callbackFn)</code></pre></div>"))))
                     ((type . "prose")
                      (value . ((id . "parameters") (title . "Parameters") (isH3 . t)
                                (content . "<dl><dt><code>callbackFn</code></dt><dd>A function.</dd></dl>"))))
                     ((type . "prose")
                      (value . ((id . "examples") (title . "Examples") (isH3 . :json-false)
                                (content . "<p>Squares.</p>"))))
                     ((type . "browser_compatibility")
                      (value . ((id . "browser_compatibility") (title . "Browser compatibility"))))
                     ((type . "prose")
                      (value . ((id . "see_also") (title . "See also") (isH3 . :json-false)
                                (content . "<p>Elsewhere.</p>"))))]))))
  "An MDN page's index.json, in short.")

(ert-deftest eglot-trx-docview-test-mdn ()
  "The `mdn' source fetches the page's JSON, or searches for it."
  (let* ((builtin (eglot-trx-docview-javascript-builtin
                   'javascript '(("Array") . "map")))
         (fetched nil)
         (pages `((,(eglot-trx-docview-javascript-mdn-url builtin)
                   . ,(json-encode eglot-trx-docview-test--mdn-page))))
         result)
    (cl-letf (((symbol-function 'eglot-trx-docview-fetch)
               (lambda (url done)
                 (push url fetched)
                 (if-let* ((page (cdr (assoc url pages))))
                     (funcall done 'ok page)
                   (funcall done 'error "HTTP 404"))
                 nil)))
      (with-temp-buffer
        (delay-mode-hooks (js-mode))
        (let ((eglot-trx-docview-sources-alist '((js-mode mdn))))
          (eglot-trx-docview-javascript--mdn-request
           (list :js-builtin builtin)
           (lambda (status payload) (setq result (cons status payload))))
          (eglot-trx-docview-test--settle (lambda () result))
          (should (eq (car result) 'ok))
          (let ((text (substring-no-properties
                       (let ((eglot-trx-docview-fill-width 70))
                         (eglot-trx-docview-javascript--mdn-render (cdr result))))))
            (should (string-prefix-p "Array.prototype.map()  MDN\n\nThe map() method"
                                     text))
            (should (string-search "map(callbackFn)" text))
            (should (string-search "Parameters" text))
            (should (string-search "A function." text))
            (dolist (absent '("Try it" "js\n" "Squares" "Elsewhere"))
              (should-not (string-search absent text)))
            ;; The page shown is not parsed again.
            (let ((eglot-trx-docview-current-key
                   (plist-get (cdr result) :mdn_url)))
              (setq result nil)
              (eglot-trx-docview-javascript--mdn-request
               (list :js-builtin builtin)
               (lambda (status payload) (setq result (cons status payload))))
              (eglot-trx-docview-test--settle (lambda () result))
              (should (plist-get (cdr result) :title))
              (should-not (plist-get (cdr result) :dom)))
            (let ((eglot-trx-docview-mdn-examples t))
              (setq result nil)
              (eglot-trx-docview-javascript--mdn-request
               (list :js-builtin builtin)
               (lambda (status payload) (setq result (cons status payload))))
              (eglot-trx-docview-test--settle (lambda () result))
              (should (string-search
                       "Squares" (eglot-trx-docview-javascript--mdn-render
                                  (cdr result))))))
          ;; Not at the expected place: MDN's search finds it.
          (let ((mixin (eglot-trx-docview-javascript-builtin
                        'dom '(("HTMLOrSVGElement") . "focus"))))
            (setf (alist-get (eglot-trx-docview-javascript--mdn-search-url mixin)
                             pages nil nil #'equal)
                  (json-encode
                   '((documents
                      . [((mdn_url . "/en-US/docs/Web/API/HTMLElement/focusin")
                          (slug . "Web/API/HTMLElement/focusin"))
                         ((mdn_url . "/en-US/docs/Web/JavaScript/focus")
                          (slug . "Web/JavaScript/focus"))
                         ((mdn_url . "/en-US/docs/Web/API/SVGElement/focus")
                          (slug . "Web/API/SVGElement/focus"))]))))
            (setf (alist-get "https://developer.mozilla.org/en-US/docs/Web/API/SVGElement/focus/index.json"
                             pages nil nil #'equal)
                  (json-encode '((doc . ((title . "SVGElement: focus() method")
                                         (mdn_url . "/en-US/docs/Web/API/SVGElement/focus")
                                         (body . []))))))
            (setq result nil fetched nil)
            (eglot-trx-docview-javascript--mdn-request
             (list :js-builtin mixin)
             (lambda (status payload) (setq result (cons status payload))))
            (eglot-trx-docview-test--settle (lambda () result))
            (should (equal (plist-get (cdr result) :title)
                           "SVGElement: focus() method"))
            (should (= (length fetched) 3))
            ;; Nowhere: nothing.
            (setq result nil)
            (eglot-trx-docview-javascript--mdn-request
             (list :js-builtin (eglot-trx-docview-javascript-builtin
                                'javascript '(nil . "Partial")))
             (lambda (status payload) (setq result (cons status payload))))
            (eglot-trx-docview-test--settle (lambda () result))
            (should (equal result '(ok)))))))))

(ert-deftest eglot-trx-docview-test-mdn-devdocs ()
  "The `mdn' and `nodejs' sections stay empty when DevDocs has the symbol."
  (let ((devdocs-data-dir (make-temp-file "eglot-trx-devdocs" t))
        (fetched nil))
    (unwind-protect
        (progn
          (dolist (doc '(("javascript" "Array.prototype.map()")
                         ("node" "fs.readFileSync()")))
            (let ((d (expand-file-name (car doc) devdocs-data-dir)))
              (make-directory d)
              (with-temp-file (expand-file-name "metadata" d)
                (prin1 `(1 (name . ,(car doc)) (slug . ,(car doc))) (current-buffer)))
              (with-temp-file (expand-file-name "index" d)
                (prin1 `((entries . [((name . ,(cadr doc)) (path . "p") (type . "t"))]))
                       (current-buffer)))))
          (cl-letf (((symbol-function 'eglot-trx-docview-fetch)
                     (lambda (url done)
                       (push url fetched)
                       (funcall done 'error "HTTP 404")
                       nil)))
            (with-temp-buffer
              (delay-mode-hooks (js-mode))
              (dolist (case `((eglot-trx-docview-javascript--mdn-request
                               :js-builtin ,(eglot-trx-docview-javascript-builtin
                                             'javascript '(("Array") . "map")))
                              (eglot-trx-docview-javascript--nodejs-request
                               :node-module "fs" :node-path "readFileSync")))
                (let (result)
                  (funcall (car case) (cdr case)
                           (lambda (status payload)
                             (setq result (cons status payload))))
                  (eglot-trx-docview-test--settle (lambda () result))
                  (should (equal result '(ok)))
                  (should-not fetched)
                  ;; Without devdocs among the sources, or if not
                  ;; preferred, the page is fetched.
                  (dolist (binding '((eglot-trx-docview-sources-alist
                                      ((js-mode lsp-hover mdn nodejs)))
                                     (eglot-trx-docview-javascript-prefer-devdocs
                                      nil)))
                    (setq result nil fetched nil)
                    (cl-progv (list (car binding)) (cdr binding)
                      (funcall (car case) (cdr case)
                               (lambda (status payload)
                                 (setq result (cons status payload))))
                      (eglot-trx-docview-test--settle (lambda () result)))
                    (should fetched)
                    (setq fetched nil)))))))
      (delete-directory devdocs-data-dir t))))

(defconst eglot-trx-docview-test--node-doc
  '((type . "module")
    (modules
     . [((textRaw . "File system") (name . "fs")
         (desc . "<p>The <code>node:fs</code> module enables interacting with the file system.</p>")
         (modules
          . [((textRaw . "Promises API") (name . "promises_api")
              (methods
               . [((textRaw . "`fsPromises.readFile(path[, options])`")
                   (name . "readFile")
                   (desc . "<p>Asynchronously reads.</p>"))]))
             ((textRaw . "Synchronous API") (name . "synchronous_api")
              (methods
               . [((textRaw . "`fs.readFileSync(path[, options])`")
                   (name . "readFileSync")
                   (signatures
                    . [((params
                         . [((textRaw . "`path` {string|Buffer} filename or file descriptor")
                             (name . "path"))
                            ((textRaw . "`options` {Object|string}")
                             (name . "options")
                             (options
                              . [((textRaw . "`encoding` {string|null} **Default:** `null`")
                                  (name . "encoding"))]))])
                        (return . ((textRaw . "Returns: {string|Buffer}"))))])
                   (desc . "<p>Returns the contents of the <code>path</code>.</p><pre><code class=\"language-mjs\">readFileSync('x');</code></pre>"))]))
             ((textRaw . "Common Objects") (name . "common_objects")
              (classes
               . [((textRaw . "Class: `fs.Stats`") (name . "fs.Stats")
                   (methods
                    . [((textRaw . "`stats.readFile()`") (name . "readFile")
                        (desc . "<p>Not this one.</p>"))]))]))])
         (stability . 2) (stabilityText . "Stable"))]))
  "nodejs.org's JSON documentation of a module, in short.")

(ert-deftest eglot-trx-docview-test-nodejs ()
  "The `nodejs' source finds the entry in nodejs.org's JSON documentation."
  (let ((json (json-parse-string (json-encode eglot-trx-docview-test--node-doc)
                                 :object-type 'plist :null-object nil
                                 :false-object nil)))
    (should (equal (plist-get (eglot-trx-docview-javascript-node-entry
                               json "fs" "readFileSync")
                              :name)
                   "readFileSync"))
    (should (equal (plist-get (eglot-trx-docview-javascript-node-entry
                               json "fs/promises" "readFile")
                              :textRaw)
                   "`fsPromises.readFile(path[, options])`"))
    (should (equal (plist-get (eglot-trx-docview-javascript-node-entry
                               json "fs" nil)
                              :name)
                   "fs"))
    (should-not (eglot-trx-docview-javascript-node-entry json "fs" "nothing")))
  (should (equal (eglot-trx-docview-javascript-node-anchor
                  "`fs.readFileSync(path[, options])`")
                 "fsreadfilesyncpath-options"))
  (should (equal (eglot-trx-docview-javascript-node-urls "fs/promises" "22")
                 '("https://nodejs.org/docs/latest-v22.x/api/fs.json"
                   "https://nodejs.org/api/fs.json")))
  (should (equal (eglot-trx-docview-javascript-node-urls "stream/web" nil)
                 '("https://nodejs.org/api/webstreams.json")))
  (let ((fetched nil)
        (eglot-trx-docview-javascript--node-json nil)
        result)
    (cl-letf (((symbol-function 'eglot-trx-docview-fetch)
               (lambda (url done)
                 (push url fetched)
                 (if (string-prefix-p "https://nodejs.org/api/" url)
                     (funcall done 'ok (json-encode eglot-trx-docview-test--node-doc))
                   ;; No documentation for that version.
                   (funcall done 'error "HTTP 404"))
                 nil)))
      (with-temp-buffer
        (delay-mode-hooks (js-mode))
        (eglot-trx-docview-javascript--nodejs-request
         '(:node-module "fs" :node-path "readFileSync" :node-version "99")
         (lambda (status payload) (setq result (cons status payload))))
        (eglot-trx-docview-test--settle (lambda () result))))
    (should (equal (reverse fetched)
                   '("https://nodejs.org/docs/latest-v99.x/api/fs.json"
                     "https://nodejs.org/api/fs.json")))
    (should (eq (car result) 'ok))
    (let* ((text (let ((eglot-trx-docview-fill-width 70))
                   (eglot-trx-docview-javascript--nodejs-render (cdr result))))
           (plain (substring-no-properties text)))
      (should (string-prefix-p "fs.readFileSync(path[, options])  nodejs.org\n"
                               plain))
      (should (equal (get-text-property (string-search "nodejs.org" text)
                                        'button-data text)
                     "https://nodejs.org/api/fs.html#fsreadfilesyncpath-options"))
      (should (string-search "path <string|Buffer> filename or file descriptor"
                             plain))
      (should (string-search "encoding <string|null> Default: null" plain))
      (should (string-search "Returns: <string|Buffer>" plain))
      (should (string-search "Returns the contents of the path." plain))
      (should (string-search "readFileSync('x');" plain)))))

(ert-deftest eglot-trx-docview-test-js-sources ()
  "JavaScript and TypeScript buffers get the JavaScript sources, in order."
  (with-temp-buffer
    (delay-mode-hooks (js-mode))
    (should (equal (eglot-trx-docview--buffer-sources)
                   '(lsp-hover mdn nodejs devdocs npm))))
  (should (equal (sort (copy-sequence '(npm devdocs nodejs lsp-hover mdn))
                       :key (lambda (name)
                              (eglot-trx-docview-source-order
                               (eglot-trx-docview--source name))))
                 '(lsp-hover mdn nodejs devdocs npm)))
  (should (eglot-trx-docview--language-mode-p "js" 'typescript-ts-mode))
  (should (eglot-trx-docview--language-mode-p "mjs" 'js-ts-mode))
  (should-not (eglot-trx-docview--language-mode-p "js" 'json-ts-mode))
  (should (eglot-trx-docview--language-mode-p "py" 'python-ts-mode)))

;;;; Go

(ert-deftest eglot-trx-docview-test-go-parse-link ()
  "gopls's links give the package, version and symbol."
  (should (equal (eglot-trx-docview-go-parse-link
                  "https://pkg.go.dev/fmt#Println")
                 '(:package "fmt" :version nil :pkgsite "fmt"
                            :symbol "Println")))
  (should (equal (eglot-trx-docview-go-parse-link
                  "https://pkg.go.dev/golang.org/x/text@v0.31.0/language#Tag.Base")
                 '(:package "golang.org/x/text/language" :version "v0.31.0"
                            :pkgsite "golang.org/x/text@v0.31.0/language"
                            :symbol "Tag.Base")))
  (should (equal (eglot-trx-docview-go-parse-link "https://pkg.go.dev/strings")
                 '(:package "strings" :version nil :pkgsite "strings"
                            :symbol nil)))
  (should-not (eglot-trx-docview-go-parse-link nil))
  (should (equal (eglot-trx-docview-go-hover-link
                  '(:contents (:kind "markdown" :value "```go\nfunc fmt.Println()\n```\n\n\
Println formats.\n\n---\n\n[`fmt.Println` on pkg.go.dev](https://pkg.go.dev/fmt#Println)")))
                 "https://pkg.go.dev/fmt#Println"))
  (should-not (eglot-trx-docview-go-hover-link
               '(:contents (:kind "plaintext" :value "func fmt.Println()")))))

(ert-deftest eglot-trx-docview-test-go-hover-symbol ()
  "Methods are named by their type, packages by nothing."
  (cl-flet ((sym (text symbol)
              (eglot-trx-docview-go-hover-symbol
               `(:contents (:kind "plaintext" :value ,text)) symbol)))
    (should (equal (sym "func (b *strings.Builder) WriteString(s string) (int, error)"
                        "WriteString")
                   "Builder.WriteString"))
    (should (equal (sym "func (Person) Greet()" "Greet") "Person.Greet"))
    (should (equal (sym "func (m *Map[K, V]) Get(k K) V" "Get") "Map.Get"))
    (should (equal (sym "func fmt.Sprintf(format string, a ...any) string"
                        "Sprintf")
                   "Sprintf"))
    (should-not (sym "package fmt\nPackage fmt implements formatted I/O." "fmt"))
    (should-not (eglot-trx-docview-go-hover-symbol
                 '(:contents (:kind "markdown" :value "```go\npackage fmt\n```"))
                 "fmt"))
    (should (equal (eglot-trx-docview-go-hover-symbol nil "x") "x"))))

(defun eglot-trx-docview-test--write (file text)
  "Write TEXT to FILE, making its directory."
  (make-directory (file-name-directory file) t)
  (write-region text nil file nil 'silent))

(ert-deftest eglot-trx-docview-test-go-package-of-dir ()
  "Packages are found from go.mod, the module cache and Go's VERSION."
  (let ((root (file-name-as-directory (make-temp-file "eglot-trx-go" t))))
    (unwind-protect
        (cl-flet ((file (name text)
                    (eglot-trx-docview-test--write (expand-file-name name root)
                                                   text))
                  (pkg (dir)
                    (eglot-trx-docview-go-package-of-dir
                     (expand-file-name dir root))))
          (file "work/go.mod" "// The module.\nmodule example.com/work\n\ngo 1.22\n")
          (file "work/a/b/x.go" "package b\n")
          (file "work/vendor/github.com/v/w/x.go" "package w\n")
          (file "mod/golang.org/x/text@v0.31.0/go.mod"
                "module golang.org/x/text\n")
          (file "mod/github.com/!burnt!sushi/toml@v1.6.0/go.mod"
                "module github.com/BurntSushi/toml\n")
          (file "goroot/VERSION" "go1.30.1\ntime 2026-12-04T21:51:27Z\n")
          (file "goroot/src/go.mod" "module std\n")
          (file "goroot/src/strings/x.go" "package strings\n")
          (file "goroot/src/cmd/go.mod" "module cmd\n")
          (should (equal (pkg "work/a/b/")
                         '(:package "example.com/work/a/b" :version nil
                                    :pkgsite "example.com/work/a/b")))
          (should (equal (pkg "work/")
                         '(:package "example.com/work" :version nil
                                    :pkgsite "example.com/work")))
          (should (equal (pkg "work/vendor/github.com/v/w/")
                         '(:package "github.com/v/w" :pkgsite "github.com/v/w")))
          (should (equal (pkg "mod/golang.org/x/text@v0.31.0/language/")
                         '(:package "golang.org/x/text/language"
                                    :version "v0.31.0"
                                    :pkgsite "golang.org/x/text@v0.31.0/language")))
          ;; The module path is read from go.mod, not decoded.
          (should (equal (plist-get (pkg "mod/github.com/!burnt!sushi/toml@v1.6.0/")
                                    :package)
                         "github.com/BurntSushi/toml"))
          (should (equal (pkg "goroot/src/strings/")
                         '(:package "strings" :version "go1.30.1"
                                    :pkgsite "strings@go1.30.1")))
          (should (equal (plist-get (pkg "goroot/src/cmd/go/") :package)
                         "cmd/go"))
          (should-not (pkg "goroot/src/"))
          (should-not (pkg "elsewhere/")))
      (delete-directory root t))))

(ert-deftest eglot-trx-docview-test-go-doc-failure ()
  "Failures are shown, unless there just is nothing to show."
  (let ((dir (make-temp-file "eglot-trx-go" t)))
    (unwind-protect
        (cl-flet ((result (script)
                    (let ((eglot-trx-docview-go-program
                           (expand-file-name "go" dir))
                          (eglot-trx-sandbox-mode nil)
                          (result nil))
                      (with-temp-file eglot-trx-docview-go-program
                        (insert "#!/bin/sh\n" script "\n"))
                      (set-file-modes eglot-trx-docview-go-program #o755)
                      (eglot-trx-docview-go--doc-request
                       '(:go-package "fmt")
                       (lambda (&rest args) (setq result args)))
                      (with-timeout (10)
                        (while (not result) (accept-process-output nil 0.01)))
                      result)))
          (should (equal "doc\n" (plist-get (cadr (result "echo doc")) :text)))
          (should (equal (result "echo 'doc: no symbol' >&2; exit 1") '(ok nil)))
          (pcase-let ((`(,status ,message)
                       (result "echo 'bwrap: no permission' >&2; exit 1")))
            (should (eq status 'error))
            (should (string-search "bwrap: no permission" message)))
          (should (string-search
                   "go mod download"
                   (cadr (result "echo 'x: module lookup disabled by GOPROXY=off' >&2; exit 1")))))
      (delete-directory dir t)))
  (should-not (get-buffer " *eglot-trx go doc*"))
  (should-not (get-buffer " *eglot-trx go doc errors*")))

(ert-deftest eglot-trx-docview-test-go-doc-args ()
  "go doc is given directories, except in the module cache."
  (should (equal (eglot-trx-docview-go-doc-args
                  '(:go-dir "/w/m/" :go-package "example.com/m"
                            :go-symbol "Person.Greet"))
                 '("--" "/w/m" "Person.Greet")))
  ;; Unexported: -u.
  (should (equal (eglot-trx-docview-go-doc-args
                  '(:go-dir "/w/m/" :go-package "example.com/m"
                            :go-symbol "count"))
                 '("-u" "--" "/w/m" "count")))
  (should (equal (eglot-trx-docview-go-doc-args
                  '(:go-dir "/w/m/" :go-symbol "Person.greet"))
                 '("-u" "--" "/w/m" "Person.greet")))
  (should (equal (eglot-trx-docview-go-doc-args
                  '(:go-dir "/mod/golang.org/x/text@v0.31.0/language/"
                            :go-package "golang.org/x/text/language"
                            :go-symbol "Tag"))
                 '("--" "golang.org/x/text/language" "Tag")))
  ;; A package.
  (should (equal (eglot-trx-docview-go-doc-args '(:go-package "fmt"))
                 '("--" "fmt")))
  (should-not (eglot-trx-docview-go-doc-args '(:names ("x")))))

(ert-deftest eglot-trx-docview-test-go-render-doc ()
  "go doc's package line is a note, and its documentation unindented."
  (let ((text (eglot-trx-docview-go-render-doc
               "package demo // import \"example.com/demo\"\n\n\
type Person struct {\n\tName string\n}\n    Person is someone.\n\n\
func NewPerson() *Person\n")))
    (should (equal (substring-no-properties text)
                   "package demo // import \"example.com/demo\"\n\n\
type Person struct {\n\tName string\n}\nPerson is someone.\n\n\
func NewPerson() *Person"))
    (should (eq (get-text-property 0 'face text) 'eglot-trx-docview-note))))

(ert-deftest eglot-trx-docview-test-go-private ()
  "Private and, by default, unversioned modules are not looked up."
  (should (eglot-trx-docview-go-private-p "corp.example.com/x/y"
                                          '("corp.example.com")))
  (should (eglot-trx-docview-go-private-p "github.com/acme/secret/z"
                                          '("github.com/acme/*" "other.org")))
  (should-not (eglot-trx-docview-go-private-p "github.com/acme"
                                              '("github.com/acme/*")))
  (should-not (eglot-trx-docview-go-private-p "github.com/other/x"
                                              '("github.com/acme/*")))
  (let ((eglot-trx-docview-go--goprivate "corp.example.com"))
    (should (equal (eglot-trx-docview-go-pkgsite-page
                    '(:go-package "strings" :go-version "go1.30.1"
                                  :go-pkgsite "strings@go1.30.1"))
                   "https://pkg.go.dev/strings@go1.30.1"))
    (should (equal (eglot-trx-docview-go-pkgsite-page
                    '(:go-package "golang.org/x/text" :go-version "v0.31.0"
                                  :go-pkgsite "golang.org/x/text@v0.31.0"))
                   "https://pkg.go.dev/golang.org/x/text@v0.31.0"))
    (should-not (eglot-trx-docview-go-pkgsite-page
                 '(:go-package "corp.example.com/lib" :go-version "v1.0.0"
                               :go-pkgsite "corp.example.com/lib@v1.0.0")))
    (should-not (eglot-trx-docview-go-pkgsite-page
                 '(:go-package "example.com/work" :go-pkgsite "example.com/work")))
    (let ((eglot-trx-docview-go-pkgsite-unversioned t))
      (should (eglot-trx-docview-go-pkgsite-page
               '(:go-package "example.com/work" :go-pkgsite "example.com/work"))))))

(defun eglot-trx-docview-test--pkgsite (symbol)
  "Return the text the `pkg-go-dev' source shows for SYMBOL of the fixture."
  (let ((html (with-temp-buffer
                (insert-file-contents
                 (expand-file-name "pkgsite/demo.html"
                                   eglot-trx-docview-test--fixtures))
                (buffer-string)))
        (eglot-trx-docview-go--goprivate "")
        url result)
    (cl-letf (((symbol-function 'eglot-trx-docview-fetch)
               (lambda (u done) (setq url u) (funcall done 'ok html) nil)))
      (eglot-trx-docview-go--pkgsite-request
       `(:go-package "example.org/demo" :go-version "v1.2.3"
                     :go-pkgsite "example.org/demo@v1.2.3" :go-symbol ,symbol)
       (lambda (status payload) (setq result (cons status payload)))))
    (eglot-trx-docview-test--settle (lambda () result))
    (should (equal url "https://pkg.go.dev/example.org/demo@v1.2.3"))
    (should (eq (car result) 'ok))
    (and (cdr result)
         (substring-no-properties
          (eglot-trx-docview-go--pkgsite-render (cdr result))))))

(ert-deftest eglot-trx-docview-test-pkgsite ()
  "The `pkg-go-dev' source shows the symbol's part of its page."
  (let ((text (eglot-trx-docview-test--pkgsite "Greet")))
    (should (string-prefix-p "pkg.go.dev · example.org/demo v1.2.3\n\n" text))
    (should (string-search "func Greet(name string) string" text))
    (should (string-search "Greet greets name." text))
    (should (string-search "fmt.Println(demo.Greet(\"Ann\"))" text))
    (should (string-search "hello Ann" text))
    (should-not (string-search "¶" text))
    (should-not (string-search "Run" text))
    (should-not (string-search "Person" text)))
  ;; A type, without its constructors and methods.
  (let ((text (eglot-trx-docview-test--pkgsite "Person")))
    (should (string-search "type Person struct {" text))
    (should (string-search "A Person is someone to greet." text))
    (should-not (string-search "NewPerson" text))
    (should-not (string-search "Hug" text)))
  (let ((text (eglot-trx-docview-test--pkgsite "Person.Hug")))
    (should (string-search "func (p *Person) Hug()" text))
    (should (string-search "Hug hugs p." text))
    (should-not (string-search "someone" text)))
  ;; Variables and constants, up to the next declaration.
  (let ((text (eglot-trx-docview-test--pkgsite "ErrRude")))
    (should (string-search "var ErrRude = errors.New(\"rude\")" text))
    (should (string-search "ErrRude is returned to rude people." text))
    (should-not (string-search "Count" text)))
  (let ((text (eglot-trx-docview-test--pkgsite "Hello")))
    (should (string-search "Hello = \"hello\" // the greeting" text))
    (should (string-search "Greetings." text))
    (should-not (string-search "View Source" text)))
  ;; The package.
  (let ((text (eglot-trx-docview-test--pkgsite nil)))
    (should (string-search "Package demo greets people." text))
    (should-not (string-search "Overview" text)))
  (should-not (eglot-trx-docview-test--pkgsite "Missing")))

(ert-deftest eglot-trx-docview-test-pkgsite-missing ()
  "Unpublished modules show nothing; other failures are errors."
  (let (result)
    (cl-letf (((symbol-function 'eglot-trx-docview-fetch)
               (lambda (_u done) (funcall done 'error "HTTP 404") nil)))
      (eglot-trx-docview-go--pkgsite-request
       '(:go-package "example.org/x" :go-version "v1.0.0"
                     :go-pkgsite "example.org/x@v1.0.0" :go-symbol "X")
       (lambda (status payload) (setq result (cons status payload)))))
    (should (equal result '(ok)))
    (cl-letf (((symbol-function 'eglot-trx-docview-fetch)
               (lambda (_u done) (funcall done 'error "HTTP 500") nil)))
      (eglot-trx-docview-go--pkgsite-request
       '(:go-package "example.org/x" :go-version "v1.0.0"
                     :go-pkgsite "example.org/x@v1.0.0" :go-symbol "X")
       (lambda (status payload) (setq result (cons status payload)))))
    (should (equal result '(error . "HTTP 500")))))

(ert-deftest eglot-trx-docview-test-go-sources ()
  "Go buffers get the Go sources."
  (let ((eglot-trx-docview-sources-alist
         (default-toplevel-value 'eglot-trx-docview-sources-alist)))
    (with-temp-buffer
      (setq major-mode 'go-ts-mode)
      (should (equal (eglot-trx-docview--buffer-sources)
                     '(lsp-hover go-doc pkg-go-dev))))))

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
