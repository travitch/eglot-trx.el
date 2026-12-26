;;; eglot-trx-sandbox-worker.el --- What the sandboxed parser runs  -*- lexical-binding: t; -*-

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

;; The function that the sandboxed Emacs of eglot-trx-sandbox.el calls,
;; by quicksand-elisp.el.  That Emacs sees little more than its own
;; installation and this file: it must not require anything that does
;; not come with Emacs.

;;; Code:

(defun eglot-trx-sandbox-worker-parse-html (html)
  "Return the DOM of the string HTML as a flat vector.
An element is its number of children, its tag, its number of
attributes, their names and values, then its children; text is a
string.  JSON nested like the DOM would be too deep to serialize."
  (let ((stack (with-temp-buffer
                 (insert html)
                 (goto-char (point-min))
                 ;; Bytes that are not UTF-8, and lone surrogates, have
                 ;; no JSON representation.
                 (while (re-search-forward
                         (rx (any (#xd800 . #xdfff) (#x3fff80 . #x3fffff)))
                         nil t)
                   (replace-match "\N{REPLACEMENT CHARACTER}" t t))
                 (list (libxml-parse-html-region (point-min) (point-max)))))
        (tokens nil))
    (while stack
      (let ((node (pop stack)))
        (cond
         ((stringp node) (push node tokens))
         ((consp node)
          (push (length (cddr node)) tokens)
          (push (symbol-name (car node)) tokens)
          (push (length (cadr node)) tokens)
          (pcase-dolist (`(,name . ,value) (cadr node))
            (push (symbol-name name) tokens)
            (push value tokens))
          (setq stack (append (cddr node) stack))))))
    (vconcat (nreverse tokens))))

(provide 'eglot-trx-sandbox-worker)
;;; eglot-trx-sandbox-worker.el ends here
