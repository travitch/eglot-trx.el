;;; eglot-trx-stratalsp-test.el --- Tests for eglot-trx-stratalsp  -*- lexical-binding: t; -*-

;;; Commentary:

;; Unit tests of the stratalsp extensions that need no server.

;;; Code:

(require 'ert)
(require 'eglot-trx-stratalsp)

(defconst eglot-trx-stratalsp-test--dump
  "== diagnostics (1)
2:5: Undeclared type or category foo.
== symbols (3)
1:7 limit [StrataLSP.SymKind.variable decl] -> 1:7 :: limit : int
3:10 area [StrataLSP.SymKind.function decl] -> 3:10 :: area : Shape -> int
3:15 s [StrataLSP.SymKind.variable decl] -> 3:15 type -> 2:10 :: s : Shape
== expressions (1)
3:20 `m[1:2]` :: int
== calls
sum -> area at [5:3, 7:9]
"
  "An analysis dump, as printed by stratalsp --dump.")

(defun eglot-trx-stratalsp-test--buttons ()
  "Return the (TEXT LINE COL) of the buttons of the current buffer."
  (let (buttons (pos (point-min)))
    (while (setq pos (next-button pos))
      (push (list (buffer-substring (button-start pos) (button-end pos))
                  (button-get pos 'line) (button-get pos 'col))
            buttons)
      (setq pos (button-end pos)))
    (nreverse buttons)))

(ert-deftest eglot-trx-stratalsp-test-buttonize ()
  (with-temp-buffer
    (insert eglot-trx-stratalsp-test--dump)
    (eglot-trx-stratalsp--buttonize (current-buffer))
    (let ((buttons (eglot-trx-stratalsp-test--buttons)))
      (should (equal (mapcar #'car buttons)
                     '("2:5" "1:7" "1:7" "3:10" "3:10" "3:15" "3:15" "2:10"
                       "3:20" "5:3" "7:9")))
      (should (equal (cdr (assoc "2:10" buttons)) '(2 10))))))

(ert-deftest eglot-trx-stratalsp-test-goto-entry ()
  (with-temp-buffer
    (insert eglot-trx-stratalsp-test--dump)
    (let ((range (eglot-trx-stratalsp--section "symbols")))
      (should range)
      ;; Inside `area': its entry.
      (eglot-trx-stratalsp--goto-entry '(3 . 12) (car range) (cdr range))
      (should (looking-at "3:10 area"))
      ;; Exactly at `s'.
      (eglot-trx-stratalsp--goto-entry '(3 . 15) (car range) (cdr range))
      (should (looking-at "3:15 s"))
      ;; Before everything: the start of the section.
      (eglot-trx-stratalsp--goto-entry '(1 . 1) (car range) (cdr range))
      (should (= (point) (car range)))))
  ;; In trees, synthetic nodes at 1:1 come after real ones; the
  ;; innermost node starting closest before the target wins.
  (with-temp-buffer
    (insert "3:1 op Core.command_typedecl
  3:1 option
  3:6 ident Key in=0
  3:9 option
    1:1 type inferred=true
4:1 op Core.command_datatypes
")
    (eglot-trx-stratalsp--goto-entry '(3 . 8) (point-min) (point-max))
    (should (looking-at "  3:6 ident Key"))))

(ert-deftest eglot-trx-stratalsp-test-outline-level ()
  (with-temp-buffer
    (insert eglot-trx-stratalsp-test--dump "  4:1 child\n    4:3 grandchild\n")
    (eglot-trx-stratalsp-dump-mode)
    (goto-char (point-min))
    (should (looking-at outline-regexp))
    (should (= (funcall outline-level) 1))
    (forward-line 1)
    (should (looking-at outline-regexp))
    (should (= (funcall outline-level) 2))
    (search-forward "  4:1")
    (beginning-of-line)
    (should (looking-at outline-regexp))
    (should (= (funcall outline-level) 3))
    (forward-line 1)
    (should (looking-at outline-regexp))
    (should (= (funcall outline-level) 4))))

(defmacro eglot-trx-stratalsp-test--with-program (body-of-script &rest body)
  "Run BODY with `program' a shell script, BODY-OF-SCRIPT, and `dump' a buffer.
`dump' is for a dump of the current buffer, whose text is \"3:15\"."
  (declare (indent 1) (debug t))
  `(let ((program (make-temp-file "eglot-trx-stratalsp-test" nil ".sh"
                                  (concat "#!/bin/sh\n" ,body-of-script)))
         (dump (generate-new-buffer "*stratalsp test*")))
     (set-file-modes program #o700)
     (unwind-protect
         (with-temp-buffer
           (insert "3:15")
           ,@body)
       (when (buffer-live-p dump) (kill-buffer dump))
       (delete-file program))))

(defun eglot-trx-stratalsp-test--wait (dump)
  "Wait until the process of the buffer DUMP has ended."
  (with-timeout (10 (ert-fail "No dump"))
    (while (buffer-local-value 'eglot-trx-stratalsp--process dump)
      (accept-process-output nil 0.01))))

(ert-deftest eglot-trx-stratalsp-test-start ()
  "A dump is shown once ready; meanwhile, the buffer keeps its text."
  (skip-unless (file-executable-p "/bin/sh"))
  (eglot-trx-stratalsp-test--with-program
      "sleep 0.2; echo '== symbols (2)'; echo '1:1 x'; cat \"$2\"; echo \" $1 $2\""
    (let ((source (current-buffer)) file)
      (with-current-buffer dump
        (eglot-trx-stratalsp--start source program "--dump"
                                    '((4 . 1) . "symbols"))
        (should (process-live-p eglot-trx-stratalsp--process))
        (should (string-prefix-p "Running " (buffer-string)))
        (eglot-trx-stratalsp-test--wait dump)
        (should-not mode-line-process)
        (should (looking-at "3:15 --dump \\(.*\\)$"))
        (setq file (match-string 1))
        (should (button-at (point)))
        ;; The temporary file is gone.
        (should-not (file-exists-p file))
        ;; Reverting keeps the text until the new one is there, and
        ;; stays on the line.
        (forward-line -1)
        (revert-buffer)
        (should (looking-at "1:1 x"))
        (eglot-trx-stratalsp-test--wait dump)
        (should (looking-at "1:1 x"))
        (should-not (string-search file (buffer-string)))))))

(ert-deftest eglot-trx-stratalsp-test-start-failure ()
  "A failure is shown, but does not replace an earlier dump."
  (skip-unless (file-executable-p "/bin/sh"))
  (eglot-trx-stratalsp-test--with-program
      "[ \"$1\" = good ] && exec echo fine; echo oops >&2; exit 3"
    (let ((source (current-buffer)) (inhibit-message t))
      (with-current-buffer dump
        (eglot-trx-stratalsp--start source program "bad" nil)
        (eglot-trx-stratalsp-test--wait dump)
        (should (string-match-p "bad failed (3): oops" (buffer-string)))
        (eglot-trx-stratalsp--start source program "good" nil)
        (eglot-trx-stratalsp-test--wait dump)
        (should (equal (buffer-string) "fine\n"))
        (eglot-trx-stratalsp--start source program "bad" nil)
        (eglot-trx-stratalsp-test--wait dump)
        (should (equal (buffer-string) "fine\n"))))))

(ert-deftest eglot-trx-stratalsp-test-start-cancel ()
  "A new dump replaces a pending one; killing the buffer ends it."
  (skip-unless (file-executable-p "/bin/sh"))
  (eglot-trx-stratalsp-test--with-program
      "[ \"$1\" = slow ] && exec sleep 30; echo \"$1\""
    (let ((source (current-buffer)) first second)
      (with-current-buffer dump
        (eglot-trx-stratalsp--start source program "slow" nil)
        (setq first eglot-trx-stratalsp--process)
        (eglot-trx-stratalsp--start source program "quick" nil)
        (should-not (process-live-p first))
        (eglot-trx-stratalsp-test--wait dump)
        (should (equal (buffer-string) "quick\n"))
        (eglot-trx-stratalsp--start source program "slow" nil)
        (setq second eglot-trx-stratalsp--process))
      (kill-buffer dump)
      (should-not (process-live-p second))
      (accept-process-output nil 0.05)
      (should-not (cl-some (lambda (b)
                             (string-prefix-p " *eglot-trx stratalsp*"
                                              (buffer-name b)))
                           (buffer-list))))))

(provide 'eglot-trx-stratalsp-test)
;;; eglot-trx-stratalsp-test.el ends here
