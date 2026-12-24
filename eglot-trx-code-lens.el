;;; eglot-trx-code-lens.el --- Code lenses  -*- lexical-binding: t; -*-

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

;; The `code-lens' extension shows the server's code lenses
;; (textDocument/codeLens): actionable annotations such as "Run test"
;; or "3 implementations".  By default the lenses that apply at point
;; are shown by ElDoc (in the echo area), and lines with lenses are
;; marked in the margin; see `eglot-trx-code-lens-display' for showing
;; them above their line, at its end, or in the header line, and
;; `eglot-trx-code-lens-indicator' for the margin.  Click a lens or a
;; margin marker, or use `eglot-trx-code-lens-execute', to run a lens's
;; command.
;;
;; The lenses that apply at point are those on its line or, if there
;; are none, those of the innermost lens whose range contains point.
;;
;; Lenses are requested asynchronously when the extension activates,
;; each time Eglot sends the server changes to the buffer, and when
;; the server asks for a refresh (workspace/codeLens/refresh).  Lenses
;; that arrive without a command are resolved (codeLens/resolve), and
;; the resolutions arriving together are rendered at once.  A lens the
;; server sends again unchanged keeps its earlier resolution, and is
;; only resolved again when shown in a window or run.
;;
;; Commands run with `eglot-execute', so commands the server expects
;; the client to implement work if an extension has registered them
;; with `eglot-trx-add-client-command' (e.g. `rust-analyzer/code-lens').

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'eglot-trx)

(defface eglot-trx-code-lens
  '((t (:inherit shadow)))
  "Face for code lenses."
  :group 'eglot-trx)

(defface eglot-trx-code-lens-indicator
  '((t (:inherit eglot-trx-code-lens)))
  "Face for the margin markers of lines with code lenses."
  :group 'eglot-trx)

(defun eglot-trx-code-lens--set-option (symbol value)
  "Set SYMBOL to VALUE and redisplay the lenses of all buffers."
  (set-default-toplevel-value symbol value)
  (when (fboundp 'eglot-trx-code-lens--redisplay-all)
    (eglot-trx-code-lens--redisplay-all)))

(define-obsolete-variable-alias 'eglot-trx-code-lens-position
  'eglot-trx-code-lens-display "0.1.0")

(defcustom eglot-trx-code-lens-display 'eldoc
  "How to show code lenses.
`eldoc': the lenses that apply at point are shown by ElDoc, after
Eglot's documentation (in the echo area, or wherever
`eldoc-display-functions' shows it).
`above': on a line above the line they are about.
`end-of-line': at the end of the line they are about.
`header-line': the lenses that apply at point, in the header line.

The lenses that apply at point are those on its line or, if there are
none, those of the innermost lens whose range contains point.
Set with Customize or `setopt' to update buffers showing lenses."
  :type '(choice (const :tag "With ElDoc (echo area)" eldoc)
                 (const :tag "On a line above" above)
                 (const :tag "At the end of the line" end-of-line)
                 (const :tag "In the header line" header-line))
  :set #'eglot-trx-code-lens--set-option
  :initialize #'custom-initialize-default
  :group 'eglot-trx)

(defcustom eglot-trx-code-lens-indicator 'right-margin
  "Margin in which to mark lines with code lenses, or nil for none.
Clicking a marker runs a lens of its line; hovering over one shows
them.  The margin is widened by the width of
`eglot-trx-code-lens-indicator-string'.
Set with Customize or `setopt' to update buffers showing lenses."
  :type '(choice (const :tag "Left margin" left-margin)
                 (const :tag "Right margin" right-margin)
                 (const :tag "No marker" nil))
  :set #'eglot-trx-code-lens--set-option
  :initialize #'custom-initialize-default
  :group 'eglot-trx)

(defcustom eglot-trx-code-lens-indicator-string "◆"
  "String marking lines with code lenses in the margin.
Set with Customize or `setopt' to update buffers showing lenses."
  :type 'string
  :set #'eglot-trx-code-lens--set-option
  :initialize #'custom-initialize-default
  :group 'eglot-trx)

(defcustom eglot-trx-code-lens-separator " | "
  "String between code lenses shown together."
  :type 'string
  :group 'eglot-trx)

;;;; State

(cl-defstruct (eglot-trx-code-lens--entry
               (:constructor eglot-trx-code-lens--make-entry
                             (start end lens &optional key state))
               (:copier nil))
  "A code lens of the buffer.
START and END are markers at the bounds of its range; LENS is the LSP
CodeLens.  KEY is the lens as the server sent it, if it came without a
command, and STATE says whether LENS still needs resolving: nil if not,
`unresolved' if it has no command yet, or `stale' if its command was
reused from an earlier, identical, lens.  ID identifies its resolve
request in flight, if any: a cell (JSON-RPC-ID).  EXTENDED is non-nil once END was
moved to the end of the defun on the lens's line, if later."
  start end lens key state id extended)

(defvar-local eglot-trx-code-lens--lenses nil
  "The buffer's code lenses: a list of `eglot-trx-code-lens--entry'.")

(defvar-local eglot-trx-code-lens--overlays nil
  "Overlays displaying the code lenses.")

(defvar-local eglot-trx-code-lens--inflight nil
  "Token of the latest code lens request, or nil.
Answers to, and resolutions for, other requests are ignored.")

(defvar-local eglot-trx-code-lens--server nil
  "The server the buffer's lenses came from.")

(defvar-local eglot-trx-code-lens--resolved nil
  "Resolved lenses by the unresolved lens they came from, or nil.
A hash table, kept for the buffer's current lenses only: a lens the
server sends again unchanged (same range and data) is shown with its
earlier resolution, and only resolved again when visible.")

(defvar-local eglot-trx-code-lens--groups-cache nil
  "The lenses grouped by line: (TICK . GROUPS), or nil.
GROUPS is the value of `eglot-trx-code-lens--groups' when
`buffer-chars-modified-tick' was TICK.")

(defvar-local eglot-trx-code-lens--timer nil
  "Timer of the pending `eglot-trx-code-lens--flush', or nil.")

(defvar-local eglot-trx-code-lens--dirty nil
  "Non-nil if the lenses changed since they were last rendered.")

(defvar-local eglot-trx-code-lens--margin nil
  "The margin widened for the indicators: (VARIABLE . WIDTH), or nil.
VARIABLE is `left-margin-width' or `right-margin-width'.")

(defvar-local eglot-trx-code-lens--header-line-lenses nil
  "The lenses the header line showed after the last command.")

(defvar eglot-trx-code-lens--flush-delay 0.05
  "Seconds to wait before rendering resolved lenses.
Resolutions arriving within that time are rendered together.")

(defun eglot-trx-code-lens--clear ()
  "Remove the lenses and their overlays."
  (eglot-trx-code-lens--cancel-resolves)
  (mapc #'delete-overlay eglot-trx-code-lens--overlays)
  (setq eglot-trx-code-lens--overlays nil)
  (dolist (entry eglot-trx-code-lens--lenses)
    (set-marker (eglot-trx-code-lens--entry-start entry) nil)
    (set-marker (eglot-trx-code-lens--entry-end entry) nil))
  (setq eglot-trx-code-lens--lenses nil
        eglot-trx-code-lens--groups-cache nil))

(defun eglot-trx-code-lens--title (lens)
  "Return the title of LSP code LENS, or nil if it has no command."
  (plist-get (plist-get lens :command) :title))

(defun eglot-trx-code-lens--groups ()
  "Return the displayable lens entries grouped by line.
A vector of (LINE-START . ENTRIES) sorted by LINE-START, ENTRIES in the
order of their ranges.  Cached until the lenses or the text change."
  (let ((tick (buffer-chars-modified-tick)))
    (if (eql (car eglot-trx-code-lens--groups-cache) tick)
        (cdr eglot-trx-code-lens--groups-cache)
      (let (groups)
        (save-excursion
          (save-restriction
            (widen)
            (dolist (entry (sort (copy-sequence eglot-trx-code-lens--lenses)
                                 :key #'eglot-trx-code-lens--entry-start))
              (when (eglot-trx-code-lens--title
                     (eglot-trx-code-lens--entry-lens entry))
                (goto-char (eglot-trx-code-lens--entry-start entry))
                (let ((bol (line-beginning-position)))
                  (if (eql bol (caar groups))
                      (push entry (cdar groups))
                    (push (list bol entry) groups)))))))
        (let ((vec (vconcat (mapcar (lambda (g)
                                      (cons (car g) (nreverse (cdr g))))
                                    (nreverse groups)))))
          (setq eglot-trx-code-lens--groups-cache (cons tick vec))
          vec)))))

(defun eglot-trx-code-lens--group-index (groups pos)
  "Return the index of the last of GROUPS starting at or before POS.
GROUPS is a value of `eglot-trx-code-lens--groups'.  Return -1 if
there is none."
  (let ((lo 0) (hi (length groups)))
    ;; The first group starting after POS is in [LO, HI].
    (while (< lo hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (car (aref groups mid)) pos)
            (setq lo (1+ mid))
          (setq hi mid))))
    (1- lo)))

(defun eglot-trx-code-lens--lines ()
  "Return the displayable lenses grouped by line.
An alist (LINE-START . LENSES), LENSES in the order of their ranges."
  (mapcar (lambda (g)
            (cons (car g) (mapcar #'eglot-trx-code-lens--entry-lens (cdr g))))
          (eglot-trx-code-lens--groups)))

(defun eglot-trx-code-lens--on-line ()
  "Return the lenses with commands on the current line, in order."
  (let* ((groups (eglot-trx-code-lens--groups))
         (bol (line-beginning-position))
         (i (eglot-trx-code-lens--group-index groups bol)))
    (when (and (>= i 0) (= (car (aref groups i)) bol))
      (mapcar #'eglot-trx-code-lens--entry-lens (cdr (aref groups i))))))

(defun eglot-trx-code-lens--defun-end (pos)
  "Return the end of the defun that begins on POS's line or contains it.
Return nil if there is none.  Uses the major mode's notion of defuns."
  (save-excursion
    (goto-char pos)
    (let ((eol (line-end-position)))
      (beginning-of-line)
      (ignore-errors
        (end-of-defun)
        (let ((end (point)))
          (and (> end pos)
               (beginning-of-defun)
               (<= (point) eol)
               end))))))

(defun eglot-trx-code-lens--entry-extent (entry)
  "Return the end of the text lens ENTRY applies to.
That is the end of its range or, if later, the end of the defun on its
line: servers often give only the range of the name of the function a
lens is about.  The defun is looked for once, the first time."
  (let ((end (eglot-trx-code-lens--entry-end entry)))
    (unless (eglot-trx-code-lens--entry-extended entry)
      (setf (eglot-trx-code-lens--entry-extended entry) t)
      (when-let* ((defun-end (save-restriction
                               (widen)
                               (eglot-trx-code-lens--defun-end
                                (eglot-trx-code-lens--entry-start entry)))))
        (when (> defun-end end)
          (set-marker end defun-end))))
    (marker-position end)))

(defun eglot-trx-code-lens--at-point ()
  "Return the lenses with commands that apply at point, in order.
Those on the current line or, if there are none, those on the line of
the innermost lens whose range contains point."
  (let* ((groups (eglot-trx-code-lens--groups))
         (pt (point))
         (i (eglot-trx-code-lens--group-index groups pt)))
    ;; No group starts on a later line before point, so the line's
    ;; group, if any, is the I-th; otherwise the innermost lens
    ;; containing point is in the last group, going back, with one.
    (if (and (>= i 0) (= (car (aref groups i)) (line-beginning-position)))
        (mapcar #'eglot-trx-code-lens--entry-lens (cdr (aref groups i)))
      (cl-loop for j downfrom i to 0
               for entries = (cdr (aref groups j))
               when (cl-some (lambda (e)
                               (<= (eglot-trx-code-lens--entry-start e)
                                   pt
                                   (eglot-trx-code-lens--entry-extent e)))
                             entries)
               return (mapcar #'eglot-trx-code-lens--entry-lens entries)))))

;;;; Display

(defvar-keymap eglot-trx-code-lens-map
  :doc "Keymap active on code lenses and their margin markers."
  "<mouse-1>" #'eglot-trx-code-lens-mouse-execute
  "<mouse-2>" #'eglot-trx-code-lens-mouse-execute
  "<header-line> <mouse-1>" #'eglot-trx-code-lens-mouse-execute
  "<header-line> <mouse-2>" #'eglot-trx-code-lens-mouse-execute
  "<left-margin> <mouse-1>" #'eglot-trx-code-lens-mouse-execute
  "<right-margin> <mouse-1>" #'eglot-trx-code-lens-mouse-execute)

(defun eglot-trx-code-lens--titles (lenses)
  "Return the titles of LENSES joined by the separator, in their face."
  (propertize (mapconcat #'eglot-trx-code-lens--title lenses
                         eglot-trx-code-lens-separator)
              'face 'eglot-trx-code-lens))

(defun eglot-trx-code-lens--format (lenses)
  "Return the clickable string displaying LENSES, a list of LSP CodeLenses."
  (mapconcat
   (lambda (lens)
     (propertize (eglot-trx-code-lens--title lens)
                 'face 'eglot-trx-code-lens
                 'mouse-face 'highlight
                 'help-echo "mouse-1: run this lens"
                 'keymap eglot-trx-code-lens-map
                 'eglot-trx-code-lens lens))
   lenses
   (propertize eglot-trx-code-lens-separator 'face 'eglot-trx-code-lens)))

(defun eglot-trx-code-lens--indicator (lenses)
  "Return the string marking a line with LENSES in the margin, or nil."
  (when eglot-trx-code-lens-indicator
    (propertize
     " " 'display
     `((margin ,eglot-trx-code-lens-indicator)
       ,(propertize eglot-trx-code-lens-indicator-string
                    'face 'eglot-trx-code-lens-indicator
                    'mouse-face 'highlight
                    'help-echo (concat (mapconcat #'eglot-trx-code-lens--title
                                                  lenses "\n")
                                       "\nmouse-1: run a lens")
                    'keymap eglot-trx-code-lens-map
                    'eglot-trx-code-lens-group lenses)))))

(defun eglot-trx-code-lens--render ()
  "Display the lenses, replacing any displayed before."
  (mapc #'delete-overlay eglot-trx-code-lens--overlays)
  (setq eglot-trx-code-lens--overlays nil
        eglot-trx-code-lens--dirty nil)
  (save-excursion
    (save-restriction
      (widen)
      (pcase-dolist (`(,bol . ,lenses) (eglot-trx-code-lens--lines))
        (goto-char bol)
        (let ((indicator (eglot-trx-code-lens--indicator lenses))
              (ovs nil))
          (pcase eglot-trx-code-lens-display
            ('above
             (let ((ov (make-overlay bol bol)))
               ;; The marker goes after the newline, on the code's line.
               (overlay-put ov 'before-string
                            (concat (make-string (current-indentation) ?\s)
                                    (eglot-trx-code-lens--format lenses)
                                    "\n" indicator))
               (push ov ovs)))
            ('end-of-line
             (let ((ov (make-overlay (line-end-position) (line-end-position)
                                     nil t nil)))
               (overlay-put ov 'after-string
                            (concat (propertize " " 'face 'eglot-trx-code-lens)
                                    (eglot-trx-code-lens--format lenses)))
               (push ov ovs))))
          (when (and indicator
                     (not (eq eglot-trx-code-lens-display 'above)))
            (let ((ov (make-overlay bol bol)))
              (overlay-put ov 'before-string indicator)
              (push ov ovs)))
          (dolist (ov ovs)
            (overlay-put ov 'eglot-trx-code-lens t)
            (push ov eglot-trx-code-lens--overlays))))))
  (when (eq eglot-trx-code-lens-display 'header-line)
    (setq eglot-trx-code-lens--header-line-lenses
          (eglot-trx-code-lens--at-point))
    (force-mode-line-update)))

;;;;; ElDoc

(defun eglot-trx-code-lens--eldoc (callback &rest _)
  "Report the lenses that apply at point to ElDoc's CALLBACK.
Meant for `eldoc-documentation-functions'."
  (when-let* (((eq eglot-trx-code-lens-display 'eldoc))
              (lenses (eglot-trx-code-lens--at-point)))
    (funcall callback (eglot-trx-code-lens--titles lenses))
    t))

;;;;; Header line

(defconst eglot-trx-code-lens--header-line-format
  '(:eval (eglot-trx-code-lens--header-line))
  "The element of `header-line-format' showing the lenses at point.")

(defun eglot-trx-code-lens--header-line ()
  "Return the header line string for the lenses at the window's point."
  (save-excursion
    (goto-char (window-point))
    (if-let* ((lenses (eglot-trx-code-lens--at-point)))
        (eglot-trx-code-lens--format lenses)
      "")))

(defun eglot-trx-code-lens--header-line-update ()
  "Update the header line if point moved to other lenses.
Meant for `post-command-hook'."
  (let ((lenses (eglot-trx-code-lens--at-point)))
    (unless (equal lenses eglot-trx-code-lens--header-line-lenses)
      (setq eglot-trx-code-lens--header-line-lenses lenses)
      (force-mode-line-update))))

(defun eglot-trx-code-lens--header-line-p ()
  "Return non-nil if the header line shows the lenses."
  (and (consp header-line-format)
       (memq eglot-trx-code-lens--header-line-format header-line-format)))

(defun eglot-trx-code-lens--header-line-setup ()
  "Show the lenses at point in the header line."
  (unless (eglot-trx-code-lens--header-line-p)
    (setq-local header-line-format
                (if header-line-format
                    (list header-line-format
                          eglot-trx-code-lens--header-line-format)
                  (list eglot-trx-code-lens--header-line-format))))
  (add-hook 'post-command-hook #'eglot-trx-code-lens--header-line-update nil t))

(defun eglot-trx-code-lens--header-line-teardown ()
  "Stop showing the lenses in the header line."
  (remove-hook 'post-command-hook #'eglot-trx-code-lens--header-line-update t)
  (setq eglot-trx-code-lens--header-line-lenses nil)
  (when (eglot-trx-code-lens--header-line-p)
    (let ((format (remq eglot-trx-code-lens--header-line-format
                        header-line-format)))
      ;; Undo the wrapping in a list done by the setup.
      (setq-local header-line-format
                  (if (cdr format) format (car format))))))

;;;;; Margin

(defun eglot-trx-code-lens--apply-margins ()
  "Make the windows showing the buffer use its margin widths."
  (dolist (window (get-buffer-window-list nil nil t))
    (set-window-margins window left-margin-width right-margin-width)))

(defun eglot-trx-code-lens--margin-setup ()
  "Widen the margin of the indicators, if any."
  (when (and eglot-trx-code-lens-indicator
             (not eglot-trx-code-lens--margin))
    (let ((var (if (eq eglot-trx-code-lens-indicator 'right-margin)
                   'right-margin-width
                 'left-margin-width))
          (width (string-width eglot-trx-code-lens-indicator-string)))
      (set (make-local-variable var) (+ (or (symbol-value var) 0) width))
      (setq eglot-trx-code-lens--margin (cons var width))
      (eglot-trx-code-lens--apply-margins))))

(defun eglot-trx-code-lens--margin-teardown ()
  "Give back the margin width taken by the indicators."
  (pcase eglot-trx-code-lens--margin
    (`(,var . ,width)
     (set var (max 0 (- (or (symbol-value var) 0) width)))
     (setq eglot-trx-code-lens--margin nil)
     (eglot-trx-code-lens--apply-margins))))

;;;;; Setup

(defun eglot-trx-code-lens--display-setup ()
  "Set up the buffer for `eglot-trx-code-lens-display' and the indicators."
  (when (eq eglot-trx-code-lens-display 'eldoc)
    ;; After Eglot's own documentation.
    (add-hook 'eldoc-documentation-functions #'eglot-trx-code-lens--eldoc 90 t))
  (when (eq eglot-trx-code-lens-display 'header-line)
    (eglot-trx-code-lens--header-line-setup))
  (eglot-trx-code-lens--margin-setup))

(defun eglot-trx-code-lens--display-teardown ()
  "Undo `eglot-trx-code-lens--display-setup'."
  (remove-hook 'eldoc-documentation-functions #'eglot-trx-code-lens--eldoc t)
  (eglot-trx-code-lens--header-line-teardown)
  (eglot-trx-code-lens--margin-teardown))

(defun eglot-trx-code-lens--redisplay-all ()
  "Redisplay the lenses of all buffers using `code-lens'.
For changes to the display options."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (eglot-trx-active-p 'code-lens)
        (eglot-trx-code-lens--display-teardown)
        (eglot-trx-code-lens--display-setup)
        (eglot-trx-code-lens--render)))))

;;;; Requests

(defun eglot-trx-code-lens--schedule-flush ()
  "Call `eglot-trx-code-lens--flush' soon, unless it is already pending.
So resolutions arriving together are rendered once."
  (unless eglot-trx-code-lens--timer
    (setq eglot-trx-code-lens--timer
          (run-with-timer eglot-trx-code-lens--flush-delay nil
                          #'eglot-trx-code-lens--flush (current-buffer)))))

(defun eglot-trx-code-lens--cancel-flush ()
  "Cancel the pending `eglot-trx-code-lens--flush', if any."
  (when eglot-trx-code-lens--timer
    (cancel-timer eglot-trx-code-lens--timer)
    (setq eglot-trx-code-lens--timer nil)))

(defun eglot-trx-code-lens--flush (buffer)
  "Resolve BUFFER's visible stale lenses, and render them if they changed."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq eglot-trx-code-lens--timer nil)
      (when (eglot-trx-active-p 'code-lens)
        (with-demoted-errors "eglot-trx code lenses: %S"
          (eglot-trx-code-lens--resolve-pending)
          (when eglot-trx-code-lens--dirty
            (eglot-trx-code-lens--render)))))))

(defun eglot-trx-code-lens--cancel-resolves ()
  "Forget the lens resolutions in flight.
Their replies are ignored, and the server is told, if Eglot tells
servers about cancelled requests (`eglot-advertise-cancellation')."
  (let ((server eglot-trx-code-lens--server))
    (dolist (entry eglot-trx-code-lens--lenses)
      (when-let* ((req (eglot-trx-code-lens--entry-id entry)))
        (setf (eglot-trx-code-lens--entry-id entry) nil)
        (when (and (car req) eglot-advertise-cancellation server
                   (jsonrpc-running-p server))
          (jsonrpc-notify server '$/cancelRequest `(:id ,(car req))))))))

(defun eglot-trx-code-lens--on-resolved (entry lens)
  "Record LENS, the resolution of the lens of ENTRY.
The lenses are rendered again soon if that changed them."
  (setf (eglot-trx-code-lens--entry-id entry) nil
        (eglot-trx-code-lens--entry-state entry) nil)
  (when (and eglot-trx-code-lens--resolved (plist-get lens :command))
    (puthash (eglot-trx-code-lens--entry-key entry) lens
             eglot-trx-code-lens--resolved))
  (unless (equal lens (eglot-trx-code-lens--entry-lens entry))
    (setf (eglot-trx-code-lens--entry-lens entry) lens)
    (setq eglot-trx-code-lens--groups-cache nil
          eglot-trx-code-lens--dirty t)
    (eglot-trx-code-lens--schedule-flush)))

(defun eglot-trx-code-lens--resolve (server buffer entry)
  "Ask SERVER to resolve the lens in ENTRY, a lens entry of BUFFER.
The reply is ignored if the request was cancelled, or ENTRY replaced."
  (let ((req (list nil)))
    (cl-flet ((current-p ()
                (and (buffer-live-p buffer)
                     (eq req (eglot-trx-code-lens--entry-id entry))))
              (give-up ()
                (setf (eglot-trx-code-lens--entry-id entry) nil
                      (eglot-trx-code-lens--entry-state entry) nil)))
      (setf (eglot-trx-code-lens--entry-id entry) req)
      (setcar req
              (car (jsonrpc-async-request
                    server :codeLens/resolve (eglot-trx-code-lens--entry-key entry)
                    :success-fn
                    (lambda (lens)
                      (when (current-p)
                        (with-current-buffer buffer
                          (eglot-trx-code-lens--on-resolved entry lens))))
                    :error-fn (lambda (_) (when (current-p) (give-up)))
                    :timeout-fn (lambda () (when (current-p) (give-up)))))))))

(defun eglot-trx-code-lens--visible-ranges ()
  "Return the ranges of the buffer shown in windows: a list (START . END)."
  (mapcar (lambda (w) (cons (window-start w) (window-end w t)))
          (get-buffer-window-list nil nil t)))

(defun eglot-trx-code-lens--resolve-pending ()
  "Resolve the lenses that need it and are not being resolved.
Those that were never resolved, and the stale ones (shown with an
earlier resolution) that are visible in a window."
  (when-let* ((server eglot-trx-code-lens--server)
              ((eglot-trx-server-capable server :codeLensProvider
                                         :resolveProvider)))
    (let ((ranges 'unknown))
      (dolist (entry eglot-trx-code-lens--lenses)
        (when (and (not (eglot-trx-code-lens--entry-id entry))
                   (pcase (eglot-trx-code-lens--entry-state entry)
                     ('unresolved t)
                     ('stale
                      (when (eq ranges 'unknown)
                        (setq ranges (eglot-trx-code-lens--visible-ranges)))
                      (let ((pos (eglot-trx-code-lens--entry-start entry)))
                        (cl-some (lambda (r) (<= (car r) pos (cdr r)))
                                 ranges)))))
          (eglot-trx-code-lens--resolve server (current-buffer) entry))))))

(defun eglot-trx-code-lens--on-scroll (_window _start)
  "Resolve the stale lenses scrolled into view, soon.
Meant for `window-scroll-functions'."
  (when (cl-some (lambda (e) (eq (eglot-trx-code-lens--entry-state e) 'stale))
                 eglot-trx-code-lens--lenses)
    (eglot-trx-code-lens--schedule-flush)))

(defun eglot-trx-code-lens--apply (server lenses)
  "Replace the buffer's lenses with LENSES, from SERVER.
Lenses without a command are resolved.  A lens the server sent last
time too, unchanged, is shown with its earlier resolution, and
resolved again only when visible in a window, or run.
A lens applies from the start of its range to its end or, if later, to
the end of the defun on its line: see `eglot-trx-code-lens--entry-extent'."
  (let ((earlier eglot-trx-code-lens--resolved)
        (resolved (make-hash-table :test #'equal)))
    (eglot-trx-code-lens--clear)
    (eglot-trx-code-lens--cancel-flush)
    (setq eglot-trx-code-lens--server server
          eglot-trx-code-lens--resolved resolved)
    (save-excursion
      (save-restriction
        (widen)
        (setq eglot-trx-code-lens--lenses
              (cl-loop with starts = (and (cl-plusp (length lenses))
                                          (eglot-trx-line-starts))
                       for lens across lenses
                       for (start . end) = (eglot-trx-range-region
                                            starts (plist-get lens :range))
                       for key = (and (not (plist-get lens :command)) lens)
                       for old = (and key earlier (gethash key earlier))
                       do (when old (puthash key old resolved))
                       collect (eglot-trx-code-lens--make-entry
                                (copy-marker start) (copy-marker end t)
                                (or old lens) key
                                (cond (old 'stale) (key 'unresolved))))))))
  (eglot-trx-code-lens--render)
  (eglot-trx-code-lens--resolve-pending))

(defun eglot-trx-code-lens--request ()
  "Request the buffer's code lenses from its server.
The answer is applied only if the buffer has not changed since, and if
no newer request was made.  Resolutions in flight are cancelled."
  (when-let* ((server (eglot-current-server)))
    (eglot--signal-textDocument/didChange)
    (eglot-trx-code-lens--cancel-resolves)
    (let ((buffer (current-buffer))
          (tick (buffer-chars-modified-tick))
          (token (make-symbol "request")))
      (setq eglot-trx-code-lens--inflight token)
      (jsonrpc-async-request
       server :textDocument/codeLens
       `(:textDocument ,(eglot--TextDocumentIdentifier))
       :success-fn
       (lambda (lenses)
         (when (and (buffer-live-p buffer)
                    (eq token (buffer-local-value
                               'eglot-trx-code-lens--inflight buffer)))
           (with-current-buffer buffer
             (when (and (eglot-trx-active-p 'code-lens)
                        (= tick (buffer-chars-modified-tick)))
               (with-demoted-errors "eglot-trx code lenses: %S"
                 (eglot-trx-code-lens--apply server (or lenses [])))))))
       :error-fn #'ignore
       :timeout-fn #'ignore))))

(defun eglot-trx-code-lens--on-change ()
  "Request new lenses after Eglot sent changes to the server.
Meant for `eglot--send-changes-hook'."
  (when (eglot-trx-active-p 'code-lens)
    (eglot-trx-code-lens--request)))

(cl-defmethod eglot-handle-request
  (server (_method (eql workspace/codeLens/refresh)))
  "Request code lenses again in SERVER's buffers using `code-lens'.
Earlier resolutions are not reused: the server said they changed."
  (dolist (buffer (eglot--managed-buffers server))
    (with-current-buffer buffer
      (when (eglot-trx-active-p 'code-lens)
        (setq eglot-trx-code-lens--resolved nil)
        (eglot-trx-code-lens--request))))
  nil)

;;;; Commands

(defun eglot-trx-code-lens--fresh (lens)
  "Return LSP code LENS, resolved again first if it is stale.
That is, if it is shown with the resolution of an earlier identical
lens, whose command may no longer be right."
  (let ((entry (cl-find lens eglot-trx-code-lens--lenses
                        :key #'eglot-trx-code-lens--entry-lens :test #'eq))
        (server eglot-trx-code-lens--server))
    (or (and entry server
             (eq (eglot-trx-code-lens--entry-state entry) 'stale)
             (when-let* ((new (with-demoted-errors "eglot-trx code lenses: %S"
                                (eglot--request
                                 server :codeLens/resolve
                                 (eglot-trx-code-lens--entry-key entry))))
                         ((plist-get new :command)))
               (eglot-trx-code-lens--on-resolved entry new)
               new))
        lens)))

(defun eglot-trx-code-lens--run (lens)
  "Run the command of LSP code LENS."
  (let ((command (or (plist-get (eglot-trx-code-lens--fresh lens) :command)
                     (user-error "This code lens has no command"))))
    (eglot-execute (eglot--current-server-or-lose) command)))

(defun eglot-trx-code-lens--choose (lenses)
  "Return one of LENSES, asking which if there are several."
  (if (cdr lenses)
      (let ((choices (mapcar (lambda (l) (cons (eglot-trx-code-lens--title l) l))
                             lenses)))
        (cdr (assoc (completing-read "Code lens: " choices nil t) choices)))
    (car lenses)))

(defun eglot-trx-code-lens-execute ()
  "Run a code lens that applies at point.
These are the lenses of the current line or, if there are none, those
of the innermost lens whose range contains point.  If there are
several, choose one."
  (interactive)
  (eglot-trx-require-active 'code-lens)
  (eglot-trx-code-lens--run
   (eglot-trx-code-lens--choose
    (or (eglot-trx-code-lens--at-point)
        (user-error "No code lens here")))))

(defun eglot-trx-code-lens-mouse-execute (event)
  "Run the code lens clicked on in EVENT.
On a margin marker, run a lens of its line, choosing one if there are
several."
  (interactive "e")
  (let* ((posn (event-start event))
         (str (posn-string posn))
         (lens (and str (get-text-property (cdr str)
                                           'eglot-trx-code-lens (car str))))
         (group (and str (get-text-property (cdr str)
                                            'eglot-trx-code-lens-group
                                            (car str)))))
    (unless (or lens group) (user-error "No code lens here"))
    (with-selected-window (posn-window posn)
      (eglot-trx-code-lens--run (or lens (eglot-trx-code-lens--choose group))))))

;;;; Activation

(defun eglot-trx-code-lens--enable ()
  "Show code lenses in this buffer."
  (add-hook 'eglot--send-changes-hook #'eglot-trx-code-lens--on-change nil t)
  (add-hook 'window-scroll-functions #'eglot-trx-code-lens--on-scroll nil t)
  (eglot-trx-code-lens--display-setup)
  (eglot-trx-code-lens--request))

(defun eglot-trx-code-lens--disable ()
  "Stop showing code lenses in this buffer."
  (remove-hook 'eglot--send-changes-hook #'eglot-trx-code-lens--on-change t)
  (remove-hook 'window-scroll-functions #'eglot-trx-code-lens--on-scroll t)
  (setq eglot-trx-code-lens--inflight nil)
  (eglot-trx-code-lens--cancel-flush)
  (eglot-trx-code-lens--display-teardown)
  (eglot-trx-code-lens--clear)
  (setq eglot-trx-code-lens--resolved nil
        eglot-trx-code-lens--server nil
        eglot-trx-code-lens--dirty nil))

(eglot-trx-define-extension code-lens
  "Show the server's code lenses (run test, N implementations...)."
  :capability '(:codeLensProvider)
  :client-capabilities
  (lambda (_server)
    '(:textDocument (:codeLens (:dynamicRegistration :json-false))
      :workspace (:codeLens (:refreshSupport t))))
  :enable #'eglot-trx-code-lens--enable
  :disable #'eglot-trx-code-lens--disable)

(provide 'eglot-trx-code-lens)
;;; eglot-trx-code-lens.el ends here
