;;; eglot-trx-sandbox-worker.el --- Parser process of eglot-trx-sandbox  -*- lexical-binding: t; -*-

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

;; The program run by the subprocess of `eglot-trx-sandbox', a batch
;; Emacs that sees little more than its own installation and this file:
;; it must not require anything that does not come with Emacs.
;;
;; It reads requests from standard input, one per line: the name of a
;; function in `eglot-trx-sandbox-worker--functions', a space, and the
;; name of a file with the function's argument, a string, in UTF-8.
;; (Large arguments would take long to write to a pipe, blocking Emacs.)
;; It answers each on standard output with one line of JSON, either the
;; function's value or an object {"error": MESSAGE}.

;;; Code:

(defconst eglot-trx-sandbox-worker--functions
  '(("parse-html" . eglot-trx-sandbox-worker--parse-html))
  "The functions that can be called: names to functions of a string.
Their values must be suitable for `json-serialize'.")

(defun eglot-trx-sandbox-worker--parse-html (html)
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

(defun eglot-trx-sandbox-worker--answer (line)
  "Return the answer to the request LINE, as unibyte JSON."
  (condition-case err
      (let* ((space (string-search " " line))
             (name (substring line 0 space))
             (function (or (cdr (assoc name eglot-trx-sandbox-worker--functions))
                           (error "Unknown function: %s" name)))
             (coding-system-for-read 'utf-8-unix))
        (json-serialize
         (funcall function (with-temp-buffer
                             (insert-file-contents (substring line (1+ space)))
                             (buffer-string)))))
    (error (json-serialize (list :error (error-message-string err))))))

(defun eglot-trx-sandbox-worker-main ()
  "Answer the requests on standard input until it is closed."
  (let (line)
    (while (setq line (condition-case nil
                          ;; Do not keep the requests in a history.
                          (read-string "" nil t)
                        (end-of-file nil)))
      ;; Unlike `princ', this writes the bytes as they are.
      (send-string-to-terminal
       (concat (eglot-trx-sandbox-worker--answer line) "\n")))))

(provide 'eglot-trx-sandbox-worker)
;;; eglot-trx-sandbox-worker.el ends here
