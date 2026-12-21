;;; eglot-trx-docview-c.el --- C and C++ support for the documentation view  -*- lexical-binding: t; -*-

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

;; C and C++ support for the documentation view.
;;
;; With clangd, the subject of the documentation view gets the
;; qualified names of the symbol at point (\"std::vector::push_back\"
;; for a call of push_back on a vector), from clangd's
;; textDocument/symbolInfo extension, and its symbol details as
;; :clangd-symbols.  The `devdocs' source looks the qualified names up
;; in the C++ document (cppreference), whose entries are named that
;; way; plain names are ambiguous there (push_back is a member of a
;; dozen containers).

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'eglot-trx)
(require 'eglot-trx-docview)

(declare-function eglot-trx-clangd-qualified-name "eglot-trx-clangd")

(defun eglot-trx-docview-c--clangd-p (server)
  "Non-nil if SERVER is clangd."
  (equal (eglot-trx-server-name server) "clangd"))

(defun eglot-trx-docview-c--add (subject infos)
  "Return SUBJECT with the clangd SymbolDetails INFOS added.
INFOS is a list; there are several for a name declared several ways,
such as std::string (a typedef of std::basic_string)."
  (require 'eglot-trx-clangd)
  (setq subject (plist-put subject :clangd-symbols infos))
  (apply #'eglot-trx-docview-add-names subject
         (mapcar #'eglot-trx-clangd-qualified-name infos)))

(defun eglot-trx-docview-c--subject (subject done)
  "Add clangd's qualified names of the symbol to SUBJECT, then call DONE."
  (let ((server (plist-get subject :server)))
    (if (not (and server (eglot-trx-docview-c--clangd-p server)))
        (progn (funcall done subject) nil)
      (let ((alive t))
        (eglot-trx-docview-lsp-request
         server :textDocument/symbolInfo (eglot--TextDocumentPositionParams)
         (lambda (infos)
           (when alive
             (funcall done (if (cl-plusp (length infos))
                               (eglot-trx-docview-c--add
                                subject (append infos nil))
                             subject)))))
        (lambda () (setq alive nil))))))

(add-hook 'eglot-trx-docview-subject-functions #'eglot-trx-docview-c--subject)

(provide 'eglot-trx-docview-c)
;;; eglot-trx-docview-c.el ends here
