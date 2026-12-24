;;; eglot-trx-selection.el --- Expand region from LSP selection ranges  -*- lexical-binding: t; -*-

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

;; The `selection-range' extension grows and shrinks the region along
;; the syntactic ranges the server reports via
;; textDocument/selectionRange.  `eglot-trx-expand-region' and
;; `eglot-trx-contract-region' can be repeated with `repeat-mode'.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'eglot-trx)

(defvar-local eglot-trx-selection--history nil
  "Regions (BEG . END) selected before the current one, newest first.")

(defun eglot-trx-selection--chain (pos)
  "Return the server's selection ranges at POS, innermost first.
Each element is a cons (BEG . END) of buffer positions."
  (let* ((res (eglot--request
               (eglot-current-server) :textDocument/selectionRange
               `(:textDocument ,(eglot--TextDocumentIdentifier)
                 :positions [,(eglot--pos-to-lsp-position pos)])))
         (sel (and (cl-plusp (length res)) (aref res 0)))
         chain)
    (when sel
      (save-excursion
        (save-restriction
          (widen)
          (let ((starts (eglot-trx-line-starts)))
            (while sel
              (push (eglot-trx-range-region starts (plist-get sel :range))
                    chain)
              (setq sel (plist-get sel :parent)))))))
    (nreverse chain)))

(defun eglot-trx-selection--next (chain beg end)
  "Return the first range of CHAIN strictly larger than BEG..END."
  (cl-find-if (lambda (r) (and (<= (car r) beg) (<= end (cdr r))
                               (< (- end beg) (- (cdr r) (car r)))))
              chain))

(defun eglot-trx-expand-region ()
  "Grow the region to the next enclosing syntactic range.
Without an active region, select the innermost range at point."
  (interactive)
  (eglot-trx-require-active 'selection-range)
  (let* ((active (use-region-p))
         (beg (if active (region-beginning) (point)))
         (end (if active (region-end) (point)))
         (next (eglot-trx-selection--next
                (eglot-trx-selection--chain beg) beg end)))
    (unless next (user-error "No larger selection range"))
    (unless (memq last-command '(eglot-trx-expand-region
                                 eglot-trx-contract-region))
      (setq eglot-trx-selection--history nil))
    (push (cons beg end) eglot-trx-selection--history)
    (if active
        (set-mark (cdr next))
      (push-mark (cdr next) t))
    (goto-char (car next))
    (activate-mark)))

(defun eglot-trx-contract-region ()
  "Undo the last `eglot-trx-expand-region'."
  (interactive)
  (eglot-trx-require-active 'selection-range)
  (unless (and eglot-trx-selection--history
               (memq last-command '(eglot-trx-expand-region
                                    eglot-trx-contract-region)))
    (user-error "No previous selection"))
  (pcase-let ((`(,beg . ,end) (pop eglot-trx-selection--history)))
    (goto-char beg)
    (if (= beg end)
        (deactivate-mark)
      (set-mark end)
      (activate-mark))))

(defvar-keymap eglot-trx-selection-repeat-map
  :doc "Repeat map for `eglot-trx-expand-region'."
  :repeat t
  "=" #'eglot-trx-expand-region
  "-" #'eglot-trx-contract-region)

(eglot-trx-define-extension selection-range
  "Expand and contract the region by syntactic selection ranges."
  :capability '(:selectionRangeProvider)
  :disable (lambda () (kill-local-variable 'eglot-trx-selection--history)))

(provide 'eglot-trx-selection)
;;; eglot-trx-selection.el ends here
