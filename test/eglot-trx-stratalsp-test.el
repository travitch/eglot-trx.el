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

(provide 'eglot-trx-stratalsp-test)
;;; eglot-trx-stratalsp-test.el ends here
