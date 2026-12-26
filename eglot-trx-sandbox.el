;;; eglot-trx-sandbox.el --- Parse untrusted data in a sandboxed process  -*- lexical-binding: t; -*-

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

;; Parsers written in C, such as libxml2, are not something to run on
;; web pages in the Emacs one works in.  `eglot-trx-sandbox-parse-html'
;; runs them in a subprocess instead: a batch Emacs, managed by
;; quicksand-elisp.el, that calls the function of
;; eglot-trx-sandbox-worker.el, confined by the sandbox profile
;; `eglot-trx-html-parser'.  That is the profile `emacs' of quicksand:
;; it has no network access, can read Emacs's installation and system
;; libraries, but not the home directory, and can neither write files
;; nor start programs.
;;
;; What it answers is JSON, bounded in size, and checked here.
;;
;; This file also has the customization group of eglot-trx's sandboxes.
;; How they are confined, and the profiles, are quicksand's to say: see
;; the group `quicksand'.

;;; Code:

(require 'cl-lib)
(require 'quicksand-elisp)

(defgroup eglot-trx-sandbox nil
  "Running programs, and parsing untrusted data, in a sandbox.
See also the group `quicksand', which confines them."
  :group 'eglot-trx
  :prefix "eglot-trx-sandbox-")

(quicksand-define-profile 'eglot-trx-html-parser
  :inherit 'emacs)

(defvar eglot-trx-sandbox--parser
  (quicksand-make-worker
   :name "html-parser"
   :profile 'eglot-trx-html-parser
   :load '("eglot-trx-sandbox-worker")
   :functions '(("parse-html" . eglot-trx-sandbox-worker-parse-html)))
  "The worker parsing HTML.")

;;;; HTML

(defun eglot-trx-sandbox--decode-dom (tokens)
  "Return the DOM represented by the vector TOKENS, or signal an error.
See `eglot-trx-sandbox-worker-parse-html' for the representation."
  (let ((i 0) (root nil)
        ;; The open elements, innermost first, each (MISSING . REVERSED):
        ;; the number of children to come, and the node so far, reversed.
        (open nil))
    (cl-flet ((next (pred)
                (let ((token (aref tokens i)))
                  (unless (funcall pred token)
                    (error "Malformed DOM"))
                  (cl-incf i)
                  token)))
      (unless (equal tokens [])
        (while (or (= i 0) open)
          (let* ((node (next (lambda (token)
                               (or (stringp token) (natnump token)))))
                 (complete t))
            (when (natnump node)
              (let ((tag (intern (next #'stringp)))
                    (attributes
                     (cl-loop repeat (next #'natnump)
                              collect (cons (intern (next #'stringp))
                                            (next #'stringp)))))
                (if (zerop node)
                    (setq node (list tag attributes))
                  (push (list node attributes tag) open)
                  (setq complete nil))))
            ;; Add the node to its parent; that may complete it, and so on.
            (while complete
              (if (null open)
                  (setq root node complete nil)
                (push node (cdar open))
                (if (zerop (cl-decf (caar open)))
                    (setq node (nreverse (cdr (pop open))))
                  (setq complete nil))))))
        (unless (= i (length tokens))
          (error "Malformed DOM")))
      root)))

(defun eglot-trx-sandbox-parse-html (html done)
  "Parse the string HTML in the sandboxed process, then call DONE.
DONE gets `ok' and the DOM, as `libxml-parse-html-region' returns it,
or `error' and a message.  Return a function as `quicksand-call'
does."
  (quicksand-call
   eglot-trx-sandbox--parser "parse-html" html
   (lambda (status value)
     (when (eq status 'ok)
       (condition-case nil
           (setq value (eglot-trx-sandbox--decode-dom value))
         (error (setq status 'error
                      value "Malformed answer of the sandboxed parser"))))
     (funcall done status value))))

(provide 'eglot-trx-sandbox)
;;; eglot-trx-sandbox.el ends here
