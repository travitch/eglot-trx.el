;;; eglot-trx-folding.el --- Hideshow folding from LSP folding ranges  -*- lexical-binding: t; -*-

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

;; The `folding' extension makes `hs-minor-mode' fold the ranges that
;; the server reports via textDocument/foldingRange, instead of what
;; the major mode would fold.  All of hideshow works as usual:
;; `hs-toggle-hiding', `hs-hide-all', `hs-hide-level', isearch, the
;; fringe or margin indicators (`hs-show-indicators'), and so on.
;; Ranges of kind "comment" are hideshow comments, so
;; `hs-hide-comments-when-hiding-all' applies to them.
;;
;; Turn on `hs-minor-mode' as you normally would, e.g. from the major
;; mode's hook; the extension takes over hideshow in buffers where it
;; is active, whether hideshow was turned on before or after Eglot
;; connected, and hands it back to the major mode when Eglot stops
;; managing the buffer.
;;
;; Hideshow describes a foldable block by three positions:
;;
;;   START  where the block "is": hideshow finds blocks by searching
;;          for their STARTs, one per line.  The first non-blank
;;          character of the range's first line.
;;   BEG    where the hidden text begins: the range's startCharacter
;;          if the server gives one, otherwise the end of its first
;;          line, so the header line stays visible.
;;   END    where the hidden text ends: the range's endCharacter if
;;          given, otherwise the end of its last line.
;;
;; Hideshow asks about blocks often, including from jit-lock to draw
;; its indicators, so the server's answers are kept in markers, which
;; move along with edits, and are never waited for.  The ranges are
;; requested asynchronously when hideshow is turned on and each time
;; Eglot sends the server changes to the buffer; an answer is applied
;; only if the buffer has not changed since its request.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'hideshow)
(require 'jit-lock)
(require 'eglot-trx)

;;;; State

(defvar-local eglot-trx-folding--blocks []
  "The server's folding ranges as hideshow blocks, sorted.
Each is a list (START BEG END KIND): markers for the positions
described in the Commentary, and the range's kind string or nil.
Sorted by START, then outermost first.")

(defvar-local eglot-trx-folding--inflight nil
  "Token of the folding range request in flight, or nil.")

(defvar-local eglot-trx-folding--saved-settings nil
  "Hideshow variables before the extension set them, or nil if it did not.
Each element is (VARIABLE LOCAL-P . VALUE).")

;;;; From LSP ranges to blocks

(defun eglot-trx-folding--line-starts ()
  "Return a vector of the beginnings of the lines of the buffer."
  (save-excursion
    (goto-char (point-min))
    (let ((starts (list (point))))
      (while (and (zerop (forward-line 1)) (not (eobp)))
        (push (point) starts))
      (vconcat (nreverse starts)))))

(defun eglot-trx-folding--position (starts line &optional character)
  "Return the position of LINE and CHARACTER (in LSP units).
STARTS is from `eglot-trx-folding--line-starts'.  Without CHARACTER,
return the end of LINE."
  (if (>= line (length starts))
      (point-max)
    (goto-char (aref starts line))
    (if character
        (funcall eglot-move-to-linepos-function character)
      (end-of-line))
    (point)))

(defun eglot-trx-folding--make-blocks (ranges)
  "Convert the LSP FoldingRange vector RANGES to a sorted list of blocks.
The positions are integers.  Ranges that hide nothing are dropped."
  (save-excursion
    (save-restriction
      (widen)
      (let* ((starts (eglot-trx-folding--line-starts))
             (blocks
              (cl-loop
               for r across ranges
               for line = (plist-get r :startLine)
               for start = (if (>= line (length starts))
                               (point-max)
                             (goto-char (aref starts line))
                             (skip-chars-forward " \t")
                             (point))
               for beg = (max start
                              (eglot-trx-folding--position
                               starts line (plist-get r :startCharacter)))
               for end = (eglot-trx-folding--position
                          starts (plist-get r :endLine)
                          (plist-get r :endCharacter))
               when (< beg end)
               collect (list start beg end (plist-get r :kind)))))
        (sort blocks :lessp (lambda (a b)
                              (or (< (car a) (car b))
                                  (and (= (car a) (car b))
                                       (> (nth 2 a) (nth 2 b)))))
              :in-place t)))))

(defun eglot-trx-folding--drop-blocks ()
  "Forget the blocks, releasing their markers."
  (cl-loop for block across eglot-trx-folding--blocks
           do (cl-loop for m in block
                       when (markerp m) do (set-marker m nil)))
  (setq eglot-trx-folding--blocks []))

(defun eglot-trx-folding--apply (ranges)
  "Replace the blocks with those of the LSP folding RANGES."
  (eglot-trx-folding--drop-blocks)
  (setq eglot-trx-folding--blocks
        (vconcat
         (mapcar (pcase-lambda (`(,start ,beg ,end ,kind))
                   (list (copy-marker start) (copy-marker beg)
                         (copy-marker end t) kind))
                 (eglot-trx-folding--make-blocks ranges))))
  (when (and hs-show-indicators (bound-and-true-p jit-lock-mode))
    (jit-lock-refontify)))

;;;; Requests

(defun eglot-trx-folding--request ()
  "Request the folding ranges of the buffer from its server.
The answer is applied only if the buffer has not changed since, and if
no newer request was made."
  (when-let* ((server (eglot-current-server)))
    (eglot--signal-textDocument/didChange)
    (let ((buffer (current-buffer))
          (tick (buffer-chars-modified-tick))
          (token (make-symbol "request")))
      (setq eglot-trx-folding--inflight token)
      (cl-flet ((current-p ()
                  (and (buffer-live-p buffer)
                       (eq token (buffer-local-value
                                  'eglot-trx-folding--inflight buffer)))))
        (jsonrpc-async-request
         server :textDocument/foldingRange
         `(:textDocument ,(eglot--TextDocumentIdentifier))
         :success-fn
         (lambda (ranges)
           (when (current-p)
             (with-current-buffer buffer
               (setq eglot-trx-folding--inflight nil)
               (when (and eglot-trx-folding--saved-settings
                          (= tick (buffer-chars-modified-tick)))
                 (with-demoted-errors "eglot-trx folding: %S"
                   (eglot-trx-folding--apply ranges))))))
         :error-fn
         (lambda (_)
           (when (current-p)
             (with-current-buffer buffer
               (setq eglot-trx-folding--inflight nil))))
         :timeout-fn
         (lambda ()
           (when (current-p)
             (with-current-buffer buffer
               (setq eglot-trx-folding--inflight nil)))))))))

(defun eglot-trx-folding--on-change ()
  "Request new folding ranges after Eglot sent changes to the server.
Meant for `eglot--send-changes-hook'."
  (when eglot-trx-folding--saved-settings
    (eglot-trx-folding--request)))

;;;; Looking up blocks

(defun eglot-trx-folding--comment-p (block)
  "Non-nil if BLOCK is a comment range."
  (equal (nth 3 block) "comment"))

(defun eglot-trx-folding--index (pos)
  "Return the index of the first block whose START is at or after POS."
  (let ((blocks eglot-trx-folding--blocks)
        (lo 0) (hi (length eglot-trx-folding--blocks)))
    (while (< lo hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (< (car (aref blocks mid)) pos)
            (setq lo (1+ mid))
          (setq hi mid))))
    lo))

(defun eglot-trx-folding--block-at (pos)
  "Return the outermost code block whose START is POS, or nil."
  (cl-loop with blocks = eglot-trx-folding--blocks
           for i from (eglot-trx-folding--index pos) below (length blocks)
           for block = (aref blocks i)
           while (= (car block) pos)
           unless (eglot-trx-folding--comment-p block) return block))

(defun eglot-trx-folding--block-around (pos &optional comment)
  "Return the innermost block with START <= POS <= END, or nil.
Only comment blocks count if COMMENT is non-nil, only code blocks
otherwise."
  (cl-loop with blocks = eglot-trx-folding--blocks
           for i downfrom (1- (eglot-trx-folding--index (1+ pos))) to 0
           for block = (aref blocks i)
           when (and (<= pos (nth 2 block))
                     (eq (and comment t)
                         (and (eglot-trx-folding--comment-p block) t)))
           return block))

(defun eglot-trx-folding--next-block (from bound comments)
  "Return the first block with FROM <= START < BOUND, or nil.
Comment blocks count only if COMMENTS is non-nil."
  (cl-loop with blocks = eglot-trx-folding--blocks
           for i from (eglot-trx-folding--index from) below (length blocks)
           for block = (aref blocks i)
           while (< (car block) bound)
           when (or comments (not (eglot-trx-folding--comment-p block)))
           return block))

;;;; Hideshow functions

(defun eglot-trx-folding--looking-at-block-start-p ()
  "Return non-nil if a block starts at point; set the match data.
The match ends where the text to hide begins.  This is the
`hs-looking-at-block-start-predicate' of the extension."
  (when-let* ((block (eglot-trx-folding--block-at (point))))
    (set-match-data (list (marker-position (nth 0 block))
                          (marker-position (nth 1 block))))
    t))

(defun eglot-trx-folding--forward-block (&optional _arg)
  "Move point from the START of a block to the END of its hidden text.
This is the `hs-forward-sexp-function' of the extension."
  (if-let* ((block (eglot-trx-folding--block-at (point))))
      (goto-char (nth 2 block))
    (signal 'scan-error (list "No folding range here" (point) (point)))))

(defun eglot-trx-folding--find-block-beginning ()
  "Move point to the START of the innermost block around point.
Return point if there is one, nil otherwise.  This is the
`hs-find-block-beginning-function' of the extension."
  (when-let* ((block (eglot-trx-folding--block-around (point))))
    (goto-char (car block))))

(defun eglot-trx-folding--find-next-block (_regexp bound comments)
  "Move point past the START of the next block before BOUND.
If COMMENTS is non-nil, comment blocks count too.  Set the match data
to the START, and return non-nil if there is a block.  This is the
`hs-find-next-block-function' of the extension."
  (when-let* ((block (eglot-trx-folding--next-block (point) bound comments)))
    (let ((start (marker-position (car block))))
      (goto-char (1+ start))
      (set-match-data (list start (1+ start)))
      t)))

(defun eglot-trx-folding--inside-comment ()
  "Return (START END) of the comment block around point, or nil.
Outside of the server's comment ranges, ask the predicate that the
major mode set up.  This is the `hs-inside-comment-predicate' of the
extension."
  (if-let* ((block (eglot-trx-folding--block-around (point) t)))
      (list (marker-position (nth 0 block)) (marker-position (nth 2 block)))
    (when-let* ((saved (assq 'hs-inside-comment-predicate
                             eglot-trx-folding--saved-settings))
                (fn (cddr saved))
                ((functionp fn)))
      (funcall fn))))

;;;; Installation

(defconst eglot-trx-folding--hideshow-settings
  '((hs-block-start-regexp . nil)
    (hs-block-start-mdata-select . 0)
    (hs-block-end-regexp . nil)
    (hs-forward-sexp-function . eglot-trx-folding--forward-block)
    (hs-adjust-block-beginning-function . identity)
    (hs-adjust-block-end-function . nil)
    (hs-find-block-beginning-function
     . eglot-trx-folding--find-block-beginning)
    (hs-find-next-block-function . eglot-trx-folding--find-next-block)
    (hs-looking-at-block-start-predicate
     . eglot-trx-folding--looking-at-block-start-p)
    (hs-inside-comment-predicate . eglot-trx-folding--inside-comment))
  "The hideshow variables the extension sets, and their values.")

(defun eglot-trx-folding--install ()
  "Point hideshow's variables at the extension's functions."
  (unless eglot-trx-folding--saved-settings
    (setq eglot-trx-folding--saved-settings
          (mapcar (lambda (setting)
                    (let ((var (car setting)))
                      (cons var (cons (local-variable-p var)
                                      (symbol-value var)))))
                  eglot-trx-folding--hideshow-settings)))
  (pcase-dolist (`(,var . ,value) eglot-trx-folding--hideshow-settings)
    (set (make-local-variable var) value)))

(defun eglot-trx-folding--uninstall ()
  "Give hideshow's variables back the values they had before."
  (pcase-dolist (`(,var ,local . ,value) eglot-trx-folding--saved-settings)
    (if local
        (set (make-local-variable var) value)
      (kill-local-variable var)))
  (setq eglot-trx-folding--saved-settings nil))

(defun eglot-trx-folding--reset ()
  "Forget the blocks, ignore any request in flight, restore hideshow."
  (setq eglot-trx-folding--inflight nil)
  (eglot-trx-folding--drop-blocks)
  (eglot-trx-folding--uninstall))

(defun eglot-trx-folding--setup-hideshow ()
  "Make `hs-minor-mode' fold the server's ranges, or stop doing so.
Meant for `hs-minor-mode-hook', where the extension adds it locally.
When hideshow is on and the extension is active, set hideshow's
variables and request the ranges; otherwise restore the variables."
  (eglot-trx-folding--reset)
  (when (and (bound-and-true-p hs-minor-mode)
             (eglot-trx-active-p 'folding))
    (eglot-trx-folding--install)
    (eglot-trx-folding--request)))

(defun eglot-trx-folding--enable ()
  "Take over hideshow in this buffer, now or when it is turned on."
  (add-hook 'hs-minor-mode-hook #'eglot-trx-folding--setup-hideshow nil t)
  (add-hook 'eglot--send-changes-hook #'eglot-trx-folding--on-change nil t)
  (when (bound-and-true-p hs-minor-mode)
    (eglot-trx-folding--setup-hideshow)))

(defun eglot-trx-folding--disable ()
  "Hand hideshow back to the major mode in this buffer."
  (remove-hook 'hs-minor-mode-hook #'eglot-trx-folding--setup-hideshow t)
  (remove-hook 'eglot--send-changes-hook #'eglot-trx-folding--on-change t)
  (eglot-trx-folding--reset))

(eglot-trx-define-extension folding
  "Make `hs-minor-mode' fold the server's folding ranges."
  :capability '(:foldingRangeProvider)
  :enable #'eglot-trx-folding--enable
  :disable #'eglot-trx-folding--disable)

(provide 'eglot-trx-folding)
;;; eglot-trx-folding.el ends here
