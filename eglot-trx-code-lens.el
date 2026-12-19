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
;; or "3 implementations", displayed above the line they are about
;; (or at its end, see `eglot-trx-code-lens-position').  Click one, or
;; use `eglot-trx-code-lens-execute' on its line, to run its command.
;;
;; Lenses are requested asynchronously when the extension activates,
;; each time Eglot sends the server changes to the buffer, and when
;; the server asks for a refresh (workspace/codeLens/refresh).  Lenses
;; that arrive without a command are resolved (codeLens/resolve).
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

(defcustom eglot-trx-code-lens-position 'above
  "Where to show code lenses: above their line, or at its end."
  :type '(choice (const :tag "On a line above" above)
                 (const :tag "At the end of the line" end-of-line))
  :group 'eglot-trx)

(defcustom eglot-trx-code-lens-separator " | "
  "String between code lenses shown on the same line."
  :type 'string
  :group 'eglot-trx)

;;;; State

(defvar-local eglot-trx-code-lens--lenses nil
  "The buffer's code lenses: a list of (MARKER . LENS).
MARKER is at the start of the lens's range; LENS is the LSP CodeLens.")

(defvar-local eglot-trx-code-lens--overlays nil
  "Overlays displaying the code lenses.")

(defvar-local eglot-trx-code-lens--inflight nil
  "Token of the latest code lens request, or nil.
Answers to, and resolutions for, other requests are ignored.")

(defun eglot-trx-code-lens--clear ()
  "Remove the lenses and their overlays."
  (mapc #'delete-overlay eglot-trx-code-lens--overlays)
  (setq eglot-trx-code-lens--overlays nil)
  (dolist (entry eglot-trx-code-lens--lenses)
    (set-marker (car entry) nil))
  (setq eglot-trx-code-lens--lenses nil))

;;;; Display

(defvar-keymap eglot-trx-code-lens-map
  :doc "Keymap active on code lenses."
  "<mouse-1>" #'eglot-trx-code-lens-mouse-execute
  "<mouse-2>" #'eglot-trx-code-lens-mouse-execute)

(defun eglot-trx-code-lens--format (lenses)
  "Return the string displaying LENSES, a list of LSP CodeLenses."
  (mapconcat
   (lambda (lens)
     (propertize (plist-get (plist-get lens :command) :title)
                 'face 'eglot-trx-code-lens
                 'mouse-face 'highlight
                 'help-echo "mouse-1: run this lens"
                 'keymap eglot-trx-code-lens-map
                 'eglot-trx-code-lens lens))
   lenses
   (propertize eglot-trx-code-lens-separator 'face 'eglot-trx-code-lens)))

(defun eglot-trx-code-lens--lines ()
  "Return the displayable lenses grouped by line.
An alist (LINE-START . LENSES), LENSES in the order of their ranges."
  (let (groups)
    (dolist (entry (sort (copy-sequence eglot-trx-code-lens--lenses)
                         :key #'car))
      (when (plist-get (plist-get (cdr entry) :command) :title)
        (let ((bol (save-excursion (goto-char (car entry))
                                   (line-beginning-position))))
          (push (cdr entry) (alist-get bol groups)))))
    (mapcar (lambda (g) (cons (car g) (nreverse (cdr g)))) (nreverse groups))))

(defun eglot-trx-code-lens--render ()
  "Display the lenses, replacing any displayed before."
  (mapc #'delete-overlay eglot-trx-code-lens--overlays)
  (setq eglot-trx-code-lens--overlays nil)
  (save-excursion
    (save-restriction
      (widen)
      (pcase-dolist (`(,bol . ,lenses) (eglot-trx-code-lens--lines))
        (goto-char bol)
        (let ((text (eglot-trx-code-lens--format lenses))
              ov)
          (if (eq eglot-trx-code-lens-position 'end-of-line)
              (progn
                (setq ov (make-overlay (line-end-position) (line-end-position)
                                       nil t nil))
                (overlay-put ov 'after-string
                             (concat (propertize " " 'face
                                                 'eglot-trx-code-lens)
                                     text)))
            (setq ov (make-overlay bol bol))
            (overlay-put ov 'before-string
                         (concat (make-string (current-indentation) ?\s)
                                 text "\n")))
          (overlay-put ov 'eglot-trx-code-lens t)
          (push ov eglot-trx-code-lens--overlays))))))

;;;; Requests

(defun eglot-trx-code-lens--resolve (server buffer token entry)
  "Ask SERVER to resolve the lens in ENTRY, a (MARKER . LENS) of BUFFER.
TOKEN is the request the lens came from."
  (jsonrpc-async-request
   server :codeLens/resolve (cdr entry)
   :success-fn
   (lambda (lens)
     (when (and (buffer-live-p buffer)
                (eq token (buffer-local-value
                           'eglot-trx-code-lens--inflight buffer)))
       (with-current-buffer buffer
         (setcdr entry lens)
         (eglot-trx-code-lens--render))))
   :error-fn #'ignore
   :timeout-fn #'ignore))

(defun eglot-trx-code-lens--apply (server lenses token)
  "Replace the buffer's lenses with LENSES, from SERVER.
Lenses without a command are resolved.  TOKEN is their request."
  (eglot-trx-code-lens--clear)
  (save-excursion
    (save-restriction
      (widen)
      (setq eglot-trx-code-lens--lenses
            (cl-loop for lens across lenses
                     for start = (car (eglot-range-region
                                       (plist-get lens :range)))
                     collect (cons (copy-marker start) lens)))))
  (eglot-trx-code-lens--render)
  (when (eglot-trx-server-capable server :codeLensProvider :resolveProvider)
    (dolist (entry eglot-trx-code-lens--lenses)
      (unless (plist-get (cdr entry) :command)
        (eglot-trx-code-lens--resolve server (current-buffer) token entry)))))

(defun eglot-trx-code-lens--request ()
  "Request the buffer's code lenses from its server.
The answer is applied only if the buffer has not changed since, and if
no newer request was made."
  (when-let* ((server (eglot-current-server)))
    (eglot--signal-textDocument/didChange)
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
                 (eglot-trx-code-lens--apply server (or lenses []) token))))))
       :error-fn #'ignore
       :timeout-fn #'ignore))))

(defun eglot-trx-code-lens--on-change ()
  "Request new lenses after Eglot sent changes to the server.
Meant for `eglot--send-changes-hook'."
  (when (eglot-trx-active-p 'code-lens)
    (eglot-trx-code-lens--request)))

(cl-defmethod eglot-handle-request
  (server (_method (eql workspace/codeLens/refresh)))
  "Request code lenses again in SERVER's buffers using `code-lens'."
  (dolist (buffer (eglot--managed-buffers server))
    (with-current-buffer buffer
      (when (eglot-trx-active-p 'code-lens)
        (eglot-trx-code-lens--request))))
  nil)

;;;; Commands

(defun eglot-trx-code-lens--run (lens)
  "Run the command of LSP code LENS."
  (let ((command (or (plist-get lens :command)
                     (user-error "This code lens has no command"))))
    (eglot-execute (eglot--current-server-or-lose) command)))

(defun eglot-trx-code-lens--on-line ()
  "Return the lenses with commands on the current line, in order."
  (let ((bol (line-beginning-position)))
    (cdr (assq bol (eglot-trx-code-lens--lines)))))

(defun eglot-trx-code-lens-execute ()
  "Run a code lens of the current line.
If the line has several, choose one."
  (interactive)
  (eglot-trx-require-active 'code-lens)
  (let* ((lenses (or (eglot-trx-code-lens--on-line)
                     (user-error "No code lens on this line")))
         (choices (mapcar (lambda (l)
                            (cons (plist-get (plist-get l :command) :title) l))
                          lenses)))
    (eglot-trx-code-lens--run
     (if (cdr choices)
         (cdr (assoc (completing-read "Code lens: " choices nil t) choices))
       (cdar choices)))))

(defun eglot-trx-code-lens-mouse-execute (event)
  "Run the code lens clicked on in EVENT."
  (interactive "e")
  (let* ((posn (event-start event))
         (str (posn-string posn))
         (lens (and str (get-text-property (cdr str)
                                           'eglot-trx-code-lens (car str)))))
    (unless lens (user-error "No code lens here"))
    (with-selected-window (posn-window posn)
      (eglot-trx-code-lens--run lens))))

;;;; Activation

(defun eglot-trx-code-lens--enable ()
  "Show code lenses in this buffer."
  (add-hook 'eglot--send-changes-hook #'eglot-trx-code-lens--on-change nil t)
  (eglot-trx-code-lens--request))

(defun eglot-trx-code-lens--disable ()
  "Stop showing code lenses in this buffer."
  (remove-hook 'eglot--send-changes-hook #'eglot-trx-code-lens--on-change t)
  (setq eglot-trx-code-lens--inflight nil)
  (eglot-trx-code-lens--clear))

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
