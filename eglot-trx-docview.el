;;; eglot-trx-docview.el --- Documentation viewer  -*- lexical-binding: t; -*-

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

;; A documentation viewer: a buffer showing the documentation of the
;; symbol at point, gathered from several sources, each in its own
;; section.  `eglot-trx-docview-toggle' shows and hides it.  It is
;; displayed in a side window or, with `eglot-trx-docview-display' set
;; to `posframe' (and the posframe package installed), in a child frame
;; at point or at a fixed place of the frame.
;;
;; - A *subject* describes the symbol at a location: its name, the
;;   language server's hover and definition, and whatever language
;;   backends add through `eglot-trx-docview-subject-functions' (a
;;   docs.rs URL, a PyPI distribution...).  It is resolved
;;   asynchronously, once per location, and shared by all sections.
;; - A *source* (`eglot-trx-docview-define-source') turns a subject
;;   into one section, asynchronously.  The generic sources are
;;   `lsp-hover' (here) and `devdocs' (eglot-trx-docview-devdocs);
;;   `docs-rs', `pypi', `javadoc', `npm', `mdn', `nodejs', `go-doc'
;;   and `pkg-go-dev' are per-language backends.
;;   `eglot-trx-docview-sources-alist' chooses the sources per mode.
;; - A *view* shows the sections for one location.  The *following*
;;   view tracks the symbol at point in the most recently used buffer
;;   where `eglot-trx-docview-mode' is on; *pinned* views stay at a
;;   location (`eglot-trx-docview-pin').
;; - Each section of each view has its own debounce timer, request
;;   generation and canceller: sections update independently, and an
;;   answer for a location the view has left is never shown.  While a
;;   section waits, its previous content stays, dimmed if it is late.
;;
;; The design follows the info view of ELPH, a Lean mode.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'dom)
(require 'shr)
(require 'url)
(require 'url-http)
(require 'eglot)
(require 'eglot-trx)
(require 'eglot-trx-cache)
(require 'eglot-trx-sandbox)

(declare-function posframe-show "ext:posframe")
(declare-function posframe-hide "ext:posframe")
(declare-function posframe-delete-frame "ext:posframe")
(declare-function posframe-workable-p "ext:posframe")
(declare-function posframe-hidehandler-when-buffer-switch "ext:posframe")

(defgroup eglot-trx-docview nil
  "Documentation viewer for the symbol at point."
  :group 'eglot-trx
  :prefix "eglot-trx-docview-")

(defface eglot-trx-docview-section-header
  '((t (:inherit font-lock-function-name-face :weight bold)))
  "Face for the header of each section of a documentation view."
  :group 'eglot-trx-docview)

(defface eglot-trx-docview-note
  '((t (:inherit shadow :slant italic)))
  "Face for notes, such as \"updating…\"."
  :group 'eglot-trx-docview)

(defface eglot-trx-docview-outdated
  '((t (:inherit shadow)))
  "Face for section content that does not describe the current symbol."
  :group 'eglot-trx-docview)

(defface eglot-trx-docview-title
  '((t (:inherit bold)))
  "Face for titles within sections, such as an entry's name."
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-sources-alist
  '(((rust-mode rust-ts-mode) lsp-hover docs-rs devdocs)
    ((python-mode python-ts-mode) lsp-hover devdocs pypi)
    ((java-mode java-ts-mode) lsp-hover javadoc devdocs)
    ((js-mode js-ts-mode typescript-ts-base-mode)
     lsp-hover mdn nodejs devdocs npm)
    ((go-mode go-ts-mode) lsp-hover go-doc pkg-go-dev)
    (t lsp-hover devdocs))
  "Which sources the documentation view shows, per major mode.
Each element is (MODES SOURCE...).  MODES is a major mode, a list of
them, or t for any mode; derived modes match.  The first matching
element is used.  Sections appear in the order of the sources'
`:order', not of this list."
  :type '(alist :key-type (choice (const :tag "Any mode" t)
                                  (symbol :tag "Major mode")
                                  (repeat :tag "Major modes" symbol))
                :value-type (repeat (symbol :tag "Source")))
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-display 'side-window
  "How the following view is displayed.
`side-window' uses `eglot-trx-docview-display-buffer-action';
`posframe' a child frame (needs the posframe package and a graphical
display; otherwise the side window is used), placed per
`eglot-trx-docview-posframe-poshandler'.  Pinned views always use
windows."
  :type '(choice (const :tag "Side window" side-window)
                 (const :tag "Posframe" posframe))
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-display-buffer-action
  '((display-buffer-reuse-window display-buffer-in-side-window)
    (side . right)
    (slot . 0)
    (window-width . 0.4)
    (preserve-size . (t . nil)))
  "Action used to display the following view in a window.
See `display-buffer' for the format."
  :type 'sexp
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-pinned-display-buffer-action
  '((display-buffer-in-side-window)
    (side . right)
    (window-width . 0.4)
    (preserve-size . (t . nil)))
  "Action used to display a new pinned view.
Each pinned view gets a side window slot of its own."
  :type 'sexp
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-posframe-poshandler nil
  "Where the posframe shows: nil for at point, or a posframe poshandler.
For example `posframe-poshandler-frame-top-right-corner' keeps the
documentation in a fixed place of the frame."
  :type '(choice (const :tag "At point" nil)
                 (function-item posframe-poshandler-frame-top-right-corner)
                 (function-item posframe-poshandler-frame-bottom-right-corner)
                 (function-item posframe-poshandler-window-top-right-corner)
                 (function :tag "Other poshandler"))
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-posframe-max-width 80
  "Maximum width of the posframe, in columns."
  :type 'natnum
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-posframe-max-height 25
  "Maximum height of the posframe, in lines."
  :type 'natnum
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-posframe-border-width 1
  "Width of the posframe's border, in pixels."
  :type 'natnum
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-dim-delay 0.3
  "Seconds a section may be pending before it is shown as outdated."
  :type 'number
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-pinned-refresh-delay 1.0
  "Seconds of no editing after which pinned views are queried again."
  :type 'number
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-network t
  "Whether sources may fetch documentation from the network.
If nil, sections that need the network (docs.rs, PyPI) stay empty."
  :type 'boolean
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-cache-ttl 3600
  "Seconds for which fetched documents are reused."
  :type 'natnum
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-failure-ttl 3600
  "Seconds during which a URL that failed to fetch is not fetched again.
\[eglot-trx-docview-clear-cache] forgets failures."
  :type 'natnum
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-cache-backend 'auto
  "Where fetched documents are cached.
`sqlite' keeps them in `eglot-trx-docview-cache-file', across
sessions; `memory' only for the session; `auto' uses sqlite if Emacs
has SQLite support."
  :type '(choice (const :tag "SQLite if available" auto)
                 (const :tag "SQLite" sqlite)
                 (const :tag "In memory" memory))
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-cache-file
  (locate-user-emacs-file "eglot-trx/docview-cache.sqlite")
  "Database file of the sqlite cache of fetched documents."
  :type 'file
  :group 'eglot-trx-docview)

;;;; Sources

(cl-defstruct (eglot-trx-docview-source
               (:constructor eglot-trx-docview--make-source)
               (:copier nil))
  "A kind of documentation; see `eglot-trx-docview-define-source'."
  name title (order 50) (delay 0.15) request render key
  (empty-policy 'hide))

(defvar eglot-trx-docview--sources (make-hash-table :test #'eq)
  "Registered sources, by name.")

(defun eglot-trx-docview-define-source (name &rest props)
  "Register the documentation source NAME, described by PROPS.

PROPS is a property list:

`:title' (string) heads the source's section.
`:order' (number) sorts sections; lower comes first.
`:delay' (seconds) is how long point must rest before requesting.
`:request' is a function of two arguments, SUBJECT and DONE.  It is
  called in the source buffer with point at the location.  SUBJECT is
  the plist described in `eglot-trx-docview-subject-functions'.  It
  must arrange for (funcall DONE STATUS PAYLOAD) to be called once,
  STATUS being `ok' or `error', and return a function that cancels the
  request, or nil.  A nil PAYLOAD with `ok' means nothing here.
`:render' is a function of a non-nil payload, returning the section
  body, a string, or nil if there is nothing to show.  It runs with
  `eglot-trx-docview-fill-width' bound to the width to fill to.
`:key', if non-nil, is a function of the payload; when two consecutive
  payloads have `equal' keys, the previous body is reused unrendered.
  While `:request' runs, `eglot-trx-docview-current-key' is the key
  of the body shown, so that a request that can tell its payload's
  key cheaply can skip reading and parsing a page: it may then pass
  DONE any payload with that key, which is not rendered.
`:empty-policy' is what an empty answer does to the section: `hide'
  (the default) removes it; `keep-dimmed' keeps the previous body,
  dimmed, with the note \"none here\".

Return NAME."
  (puthash name (apply #'eglot-trx-docview--make-source :name name props)
           eglot-trx-docview--sources)
  name)

(defvar eglot-trx-docview-current-key nil
  "While a source's `:request' runs, the key of the body it shows.
That is the `:key' of the payload last rendered in the section, or nil
if the section shows nothing or no up-to-date body.  See
`eglot-trx-docview-define-source'.")

(defun eglot-trx-docview--source (name)
  "Return the source named NAME, or signal an error."
  (or (gethash name eglot-trx-docview--sources)
      (error "Unknown documentation source: %S" name)))

(defun eglot-trx-docview--buffer-sources ()
  "Return the names of the sources for the current buffer."
  (cl-loop for (modes . sources) in eglot-trx-docview-sources-alist
           when (eglot-trx--mode-matches-p modes major-mode)
           return (cl-remove-if-not
                   (lambda (s) (gethash s eglot-trx-docview--sources))
                   sources)))

;;;; Subjects

(defvar eglot-trx-docview-subject-functions nil
  "Functions adding to the subject of a documentation view.
The subject describes the symbol at a location.  It is a plist with:

  :buffer       the source buffer
  :position     the location
  :symbol       the symbol at the location, a string, or nil
  :names        names to look the symbol up by, most qualified first,
                such as (\"os.path.join\" \"join\")
  :server       the Eglot server, or nil
  :hover        the server's Hover at the location, or nil
  :definitions  a list of the server's Locations for the definition

Each function is called with the subject and a function DONE, in the
source buffer with point at the location, one after the other.  It
must call DONE once with the subject, to which it may have added
properties (backends add keys such as :external-docs or
:distribution), and returns a function that cancels its work, or
nil.  It should check itself whether it applies, e.g. by mode or
server.")

(defvar eglot-trx-docview-fill-width 72
  "Column width that renderers fill to.
Bound around `:render' functions to the width of the view's window.")

(defvar eglot-trx-docview--code-mode nil
  "Major mode of the source buffer, bound around `:render' functions.")

(defun eglot-trx-docview-add-names (subject &rest names)
  "Return SUBJECT with NAMES before its other :names, without duplicates."
  (plist-put subject :names
             (delete-dups (append (delq nil names)
                                  (plist-get subject :names)))))

(defun eglot-trx-docview-lsp-request (server method params done)
  "Send request METHOD with PARAMS to SERVER.
Call DONE with the result, or with nil if the request fails."
  (jsonrpc-async-request server method params
                         :success-fn done
                         :error-fn (lambda (_) (funcall done nil))
                         :timeout-fn (lambda () (funcall done nil))))

(defun eglot-trx-docview--lsp-subject (subject done)
  "Add the server's hover and definitions to SUBJECT, then call DONE.
Return a canceller."
  (let* ((server (plist-get subject :server))
         (alive t)
         (pending 0)
         (finish (lambda ()
                   (when (and alive (zerop (cl-decf pending)))
                     (funcall done subject)))))
    (eglot--signal-textDocument/didChange)
    (let ((params (eglot--TextDocumentPositionParams)))
      (cl-flet ((ask (capability method key)
                  (when (eglot-trx-server-capable server capability)
                    (cl-incf pending)
                    (eglot-trx-docview-lsp-request
                     server method params
                     (lambda (result)
                       (when alive
                         (setq subject
                               (plist-put subject key
                                          (if (eq key :definitions)
                                              (eglot-trx-docview--locations
                                               result)
                                            result))))
                       (funcall finish))))))
        (cl-incf pending)
        (ask :hoverProvider :textDocument/hover :hover)
        (ask :definitionProvider :textDocument/definition :definitions)
        (funcall finish)))
    (lambda () (setq alive nil))))

(defun eglot-trx-docview--locations (result)
  "Return the Locations of a definition RESULT, as a list.
Location, Location[] and LocationLink[] are accepted."
  (cond ((null result) nil)
        ((and (listp result) (plist-get result :uri)) (list result))
        (t (cl-loop for l across result
                    collect (if (plist-get l :targetUri)
                                (list :uri (plist-get l :targetUri)
                                      :range (plist-get
                                              l :targetSelectionRange))
                              l)))))

(defun eglot-trx-docview--resolve-subject (done)
  "Resolve the subject at point, then call DONE with it, or with nil.
Nil means there is no symbol here.  Return a canceller."
  (let* ((buffer (current-buffer))
         (pos (point))
         (symbol (thing-at-point 'symbol t))
         (server (and (eglot-managed-p) (eglot-current-server)))
         (subject (list :buffer buffer :position pos :symbol symbol
                        :names (and symbol (list symbol)) :server server))
         (cancel nil)
         (alive t)
         (functions eglot-trx-docview-subject-functions))
    (cl-labels
        ((in-place (fn)
           (if (buffer-live-p buffer)
               (with-current-buffer buffer
                 (save-excursion
                   (goto-char (min pos (point-max)))
                   (funcall fn)))
             (setq alive nil)
             (funcall done nil)))
         (next (subject)
           (when alive
             (if-let* ((fn (pop functions)))
                 (in-place
                  (lambda ()
                    (let ((called nil))
                      (condition-case err
                          (setq cancel
                                (funcall fn subject
                                         (lambda (s)
                                           (unless called
                                             (setq called t)
                                             (next (or s subject))))))
                        (error
                         (message "eglot-trx-docview: %s: %s" fn
                                  (error-message-string err))
                         (unless called
                           (setq called t)
                           (next subject)))))))
               (setq alive nil)
               (funcall done
                        (and (or (plist-get subject :names)
                                 (plist-get subject :hover))
                             subject))))))
      (if server
          (setq cancel (eglot-trx-docview--lsp-subject subject #'next))
        (next subject)))
    (lambda ()
      (setq alive nil)
      (when cancel (ignore-errors (funcall cancel))))))

;;;; Views and sections

(cl-defstruct (eglot-trx-docview--section
               (:constructor eglot-trx-docview--make-section (source))
               (:copier eglot-trx-docview--copy-section))
  source
  status          ; nil (never answered), `ok', `empty' or `error'
  content         ; last non-empty body
  key             ; key of the payload that produced `content'
  note            ; header note for `empty' and `error'
  pending         ; float-time since which it is pending, or nil
  (gen 0)         ; generation of the current request
  cancel          ; canceller of the in-flight request
  timer           ; debounce timer
  drawn)          ; what is drawn: (HEADER BODY DIMMED), or nil

(cl-defstruct (eglot-trx-docview--view
               (:constructor eglot-trx-docview--make-view)
               (:copier nil))
  buffer          ; the view's buffer
  following       ; non-nil for the following view
  display         ; `posframe' or `window'
  active          ; for posframe views: whether the user wants it shown
  marker          ; location
  tick            ; `buffer-chars-modified-tick' when located
  sources         ; source names
  sections        ; `eglot-trx-docview--section's, in source order
  subject-status  ; nil, `pending' or `done'
  subject         ; the resolved subject
  subject-waiters ; list of (FN) waiting for the subject
  subject-cancel  ; canceller of the subject's resolution
  (subject-gen 0)
  dim-timer
  refresh-timer)

(defvar eglot-trx-docview--following nil
  "The following view, or nil.")

(defvar eglot-trx-docview--pinned nil
  "The live pinned views.")

(defvar eglot-trx-docview--last-buffer nil
  "The source buffer where a command was most recently run.")

(defvar-local eglot-trx-docview--view nil
  "In a view buffer, its `eglot-trx-docview--view'.")

(defun eglot-trx-docview--live-p (view)
  "Return non-nil if VIEW's buffer is live."
  (and view (buffer-live-p (eglot-trx-docview--view-buffer view))))

(defun eglot-trx-docview--posframe-view-p (view)
  "Return non-nil if VIEW is displayed in a posframe."
  (eq (eglot-trx-docview--view-display view) 'posframe))

(defun eglot-trx-docview--visible-p (view)
  "Return non-nil if VIEW is displayed in some window."
  (and (eglot-trx-docview--live-p view)
       (get-buffer-window (eglot-trx-docview--view-buffer view) 'visible)))

(defun eglot-trx-docview--shown-p (view)
  "Return non-nil if VIEW is shown, or, for a posframe, meant to be."
  (and (eglot-trx-docview--live-p view)
       (if (eglot-trx-docview--posframe-view-p view)
           (eglot-trx-docview--view-active view)
         (eglot-trx-docview--visible-p view))))

(defun eglot-trx-docview--location-buffer (view)
  "Return the live source buffer of VIEW's location, or nil."
  (when-let* ((marker (eglot-trx-docview--view-marker view))
              (buffer (marker-buffer marker)))
    (and (buffer-live-p buffer) buffer)))

(defun eglot-trx-docview--describe-location (view)
  "Return VIEW's location as SYMBOL (BUFFER:LINE), or nil."
  (when-let* ((buffer (eglot-trx-docview--location-buffer view)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (eglot-trx-docview--view-marker view))
        (let ((symbol (thing-at-point 'symbol t)))
          (format "%s%s:%d" (if symbol (concat symbol " in ") "")
                  (buffer-name) (line-number-at-pos)))))))

(defun eglot-trx-docview--section-of (view name)
  "Return the section of VIEW for source NAME, or nil."
  (cl-find name (eglot-trx-docview--view-sections view)
           :key #'eglot-trx-docview--section-source))

(defun eglot-trx-docview--set-sources (view sources)
  "Give VIEW one fresh section per member of SOURCES, sorted by order.
Does nothing if VIEW already has exactly these sources."
  (let ((sources (sort (copy-sequence sources)
                       :key (lambda (name)
                              (eglot-trx-docview-source-order
                               (eglot-trx-docview--source name))))))
    (unless (equal sources (eglot-trx-docview--view-sources view))
      (mapc #'eglot-trx-docview--abort (eglot-trx-docview--view-sections view))
      (setf (eglot-trx-docview--view-sources view) sources
            (eglot-trx-docview--view-sections view)
            (mapcar #'eglot-trx-docview--make-section sources))
      (with-current-buffer (eglot-trx-docview--view-buffer view)
        (let ((inhibit-read-only t))
          (erase-buffer))))))

(defun eglot-trx-docview--abort (section)
  "Cancel SECTION's timer and in-flight request; outdate its responses."
  (when-let* ((timer (eglot-trx-docview--section-timer section)))
    (cancel-timer timer))
  (when-let* ((cancel (eglot-trx-docview--section-cancel section)))
    (ignore-errors (funcall cancel)))
  (cl-incf (eglot-trx-docview--section-gen section))
  (setf (eglot-trx-docview--section-timer section) nil
        (eglot-trx-docview--section-cancel section) nil))

(defun eglot-trx-docview--reset-subject (view)
  "Forget VIEW's subject and cancel its resolution."
  (when-let* ((cancel (eglot-trx-docview--view-subject-cancel view)))
    (ignore-errors (funcall cancel)))
  (cl-incf (eglot-trx-docview--view-subject-gen view))
  (setf (eglot-trx-docview--view-subject-status view) nil
        (eglot-trx-docview--view-subject view) nil
        (eglot-trx-docview--view-subject-waiters view) nil
        (eglot-trx-docview--view-subject-cancel view) nil))

(defun eglot-trx-docview--with-subject (view fn)
  "Call FN with VIEW's subject once it is resolved.
Return a function that cancels the call."
  (pcase (eglot-trx-docview--view-subject-status view)
    ('done (funcall fn (eglot-trx-docview--view-subject view)) nil)
    (status
     (let ((waiter (list fn)))
       (push waiter (eglot-trx-docview--view-subject-waiters view))
       (unless (eq status 'pending)
         (eglot-trx-docview--start-subject view))
       (lambda ()
         (setf (eglot-trx-docview--view-subject-waiters view)
               (delq waiter (eglot-trx-docview--view-subject-waiters view))))))))

(defun eglot-trx-docview--start-subject (view)
  "Start resolving VIEW's subject."
  (let ((gen (cl-incf (eglot-trx-docview--view-subject-gen view)))
        (buffer (eglot-trx-docview--location-buffer view)))
    (setf (eglot-trx-docview--view-subject-status view) 'pending)
    (cl-flet ((finish (subject)
                (when (eql gen (eglot-trx-docview--view-subject-gen view))
                  (let ((waiters (reverse (eglot-trx-docview--view-subject-waiters
                                           view))))
                    (setf (eglot-trx-docview--view-subject-status view) 'done
                          (eglot-trx-docview--view-subject view) subject
                          (eglot-trx-docview--view-subject-waiters view) nil
                          (eglot-trx-docview--view-subject-cancel view) nil)
                    (dolist (waiter waiters)
                      (funcall (car waiter) subject))))))
      (if (not buffer)
          (finish nil)
        (let ((cancel (with-current-buffer buffer
                        (save-excursion
                          (goto-char (eglot-trx-docview--view-marker view))
                          (condition-case err
                              (eglot-trx-docview--resolve-subject #'finish)
                            (error
                             (message "eglot-trx-docview: %s"
                                      (error-message-string err))
                             (finish nil)
                             nil))))))
          (when (eq (eglot-trx-docview--view-subject-status view) 'pending)
            (setf (eglot-trx-docview--view-subject-cancel view) cancel)))))))

;;;; Creating and killing views

(defun eglot-trx-docview--create-view (name following display)
  "Create a view in a new buffer named NAME.
FOLLOWING and DISPLAY are as in the struct."
  (let* ((buffer (generate-new-buffer name))
         (view (eglot-trx-docview--make-view :buffer buffer
                                             :following following
                                             :display display)))
    (with-current-buffer buffer
      (eglot-trx-docview-view-mode)
      (setq eglot-trx-docview--view view)
      (when (eq display 'posframe)
        (setq-local header-line-format nil
                    mode-line-format nil))
      (add-hook 'kill-buffer-hook #'eglot-trx-docview--view-killed nil t))
    (if following
        (setq eglot-trx-docview--following view)
      (push view eglot-trx-docview--pinned))
    view))

(defun eglot-trx-docview--view-killed ()
  "Release what the view of the current buffer holds."
  (when-let* ((view eglot-trx-docview--view))
    (mapc #'eglot-trx-docview--abort (eglot-trx-docview--view-sections view))
    (eglot-trx-docview--reset-subject view)
    (dolist (timer (list (eglot-trx-docview--view-dim-timer view)
                         (eglot-trx-docview--view-refresh-timer view)))
      (when timer (cancel-timer timer)))
    (when-let* ((marker (eglot-trx-docview--view-marker view)))
      (set-marker marker nil))
    (when (and (eglot-trx-docview--posframe-view-p view)
               (fboundp 'posframe-delete-frame))
      (ignore-errors (posframe-delete-frame (current-buffer))))
    (if (eq view eglot-trx-docview--following)
        (setq eglot-trx-docview--following nil)
      (setq eglot-trx-docview--pinned
            (delq view eglot-trx-docview--pinned)))))

(defun eglot-trx-docview--want-posframe-p ()
  "Return non-nil if the following view should use a posframe."
  (and (eq eglot-trx-docview-display 'posframe)
       (or (and (require 'posframe nil t) (posframe-workable-p))
           (progn (message "Posframe unavailable; using a window")
                  nil))))

(defun eglot-trx-docview--following-view ()
  "Return the following view, creating it if needed.
A view displayed differently from `eglot-trx-docview-display' is
replaced."
  (let ((display (if (eglot-trx-docview--want-posframe-p) 'posframe 'window))
        (view eglot-trx-docview--following))
    (when (and (eglot-trx-docview--live-p view)
               (not (eq display (eglot-trx-docview--view-display view))))
      (kill-buffer (eglot-trx-docview--view-buffer view)))
    (if (eglot-trx-docview--live-p eglot-trx-docview--following)
        eglot-trx-docview--following
      (eglot-trx-docview--create-view "*eglot-trx-docs*" t display))))

;;;; Scheduling

(defun eglot-trx-docview--relocate (view buffer pos)
  "Move VIEW to POS in BUFFER and schedule all its sections."
  (if-let* ((marker (eglot-trx-docview--view-marker view)))
      (set-marker marker pos buffer)
    (setf (eglot-trx-docview--view-marker view)
          (with-current-buffer buffer (copy-marker pos))))
  (setf (eglot-trx-docview--view-tick view)
        (with-current-buffer buffer (buffer-chars-modified-tick)))
  (eglot-trx-docview--set-sources view (with-current-buffer buffer
                                         (eglot-trx-docview--buffer-sources)))
  (eglot-trx-docview--schedule-all view nil
                                   (with-current-buffer buffer
                                     (eglot-trx-docview--unsent-delay))))

(defun eglot-trx-docview--unsent-delay ()
  "Return the least seconds to wait before asking about this buffer.
Requests send the server the changes Eglot holds back until Emacs is
idle for `eglot-send-changes-idle-time', which also makes other
extensions send theirs.  So if there are such changes, wait as long as
Eglot does, rather than ask between keystrokes."
  (if (and (eglot-managed-p) eglot--recent-changes)
      eglot-send-changes-idle-time
    0))

(defun eglot-trx-docview--schedule-all (view immediately &optional least)
  "Outdate every section of VIEW and schedule its request.
If IMMEDIATELY, request without waiting for the sources' delays.
Otherwise wait for at least LEAST seconds, if non-nil."
  (eglot-trx-docview--reset-subject view)
  (let* ((least (or least 0))
         ;; What is shown is not late before the requests are due.
         (since (+ (float-time) least)))
    (dolist (section (eglot-trx-docview--view-sections view))
      (eglot-trx-docview--abort section)
      (unless (eglot-trx-docview--section-pending section)
        (setf (eglot-trx-docview--section-pending section) since))
      (let ((source (eglot-trx-docview--source
                     (eglot-trx-docview--section-source section))))
        (setf (eglot-trx-docview--section-timer section)
              (run-with-timer (if immediately 0
                                (max least
                                     (eglot-trx-docview-source-delay source)))
                              nil #'eglot-trx-docview--fetch view section)))))
  (eglot-trx-docview--schedule-dim view))

(defun eglot-trx-docview--schedule-dim (view)
  "Redraw VIEW once its pending sections are due to be dimmed."
  (unless (and (eglot-trx-docview--view-dim-timer view)
               (memq (eglot-trx-docview--view-dim-timer view) timer-list))
    (setf (eglot-trx-docview--view-dim-timer view)
          (run-with-timer eglot-trx-docview-dim-delay nil
                          (lambda ()
                            (setf (eglot-trx-docview--view-dim-timer view) nil)
                            (when (eglot-trx-docview--live-p view)
                              (eglot-trx-docview--redraw view)))))))

(defun eglot-trx-docview--fetch (view section)
  "Send SECTION's request for VIEW's location."
  (setf (eglot-trx-docview--section-timer section) nil)
  (when (eglot-trx-docview--live-p view)
    (let* ((source (eglot-trx-docview--source
                    (eglot-trx-docview--section-source section)))
           (gen (cl-incf (eglot-trx-docview--section-gen section)))
           (answered nil)
           (inner nil)
           (done (lambda (status payload)
                   (setq answered t)
                   (eglot-trx-docview--receive view section gen status
                                               payload)))
           (outer
            (eglot-trx-docview--with-subject
             view
             (lambda (subject)
               (let ((buffer (eglot-trx-docview--location-buffer view)))
                 (if (not (and subject buffer))
                     (funcall done 'ok nil)
                   (with-current-buffer buffer
                     (save-excursion
                       (goto-char (eglot-trx-docview--view-marker view))
                       (condition-case err
                           (let ((eglot-trx-docview-current-key
                                  (and (eq (eglot-trx-docview--section-status
                                            section)
                                           'ok)
                                       (eglot-trx-docview--section-key
                                        section))))
                             (setq inner (funcall
                                          (eglot-trx-docview-source-request
                                           source)
                                          subject done)))
                         (error (funcall done 'error
                                         (error-message-string err))))))))))))
      ;; DONE may already have run, synchronously.
      (when (and (not answered)
                 (eql gen (eglot-trx-docview--section-gen section)))
        (setf (eglot-trx-docview--section-cancel section)
              (lambda ()
                (when outer (funcall outer))
                (when inner (funcall inner))))))))

(defun eglot-trx-docview--error-note (payload)
  "Return a header note for a failed request with PAYLOAD."
  (concat "error"
          (when-let* ((message (cond ((stringp payload) payload)
                                     ((listp payload)
                                      (plist-get payload :message)))))
            (concat ": " (car (split-string message "\n"))))))

(defun eglot-trx-docview--fill-width (view)
  "Return the width to fill VIEW's content to."
  (if-let* ((window (get-buffer-window (eglot-trx-docview--view-buffer view)
                                       'visible)))
      (max 20 (1- (window-body-width window)))
    (if (eglot-trx-docview--posframe-view-p view)
        (1- eglot-trx-docview-posframe-max-width)
      72)))

(defun eglot-trx-docview--receive (view section gen status payload)
  "Record the response of SECTION's request number GEN for VIEW.
STATUS and PAYLOAD are as passed to a source's DONE.  Responses of
outdated requests are ignored."
  (when (and (eglot-trx-docview--live-p view)
             (eql gen (eglot-trx-docview--section-gen section)))
    (let ((source (eglot-trx-docview--source
                   (eglot-trx-docview--section-source section))))
      (setf (eglot-trx-docview--section-cancel section) nil
            (eglot-trx-docview--section-pending section) nil)
      (if (not (eq status 'ok))
          (setf (eglot-trx-docview--section-status section) 'error
                (eglot-trx-docview--section-note section)
                (eglot-trx-docview--error-note payload))
        (condition-case err
            (let* ((keyfn (eglot-trx-docview-source-key source))
                   (key (and payload keyfn (funcall keyfn payload)))
                   (reuse (and key
                               (eq (eglot-trx-docview--section-status section)
                                   'ok)
                               (equal key (eglot-trx-docview--section-key
                                           section))))
                   (content
                    (cond (reuse (eglot-trx-docview--section-content section))
                          (payload
                           ;; The current buffer may be any, in the
                           ;; callback of a process.
                           (let ((eglot-trx-docview-fill-width
                                  (eglot-trx-docview--fill-width view))
                                 (eglot-trx-docview--code-mode
                                  (when-let* ((buffer
                                               (eglot-trx-docview--location-buffer
                                                view)))
                                    (buffer-local-value 'major-mode buffer))))
                             (funcall (eglot-trx-docview-source-render source)
                                      payload))))))
              (when (and content (string-empty-p (string-trim content)))
                (setq content nil))
              (if content
                  (setf (eglot-trx-docview--section-status section) 'ok
                        (eglot-trx-docview--section-content section) content
                        (eglot-trx-docview--section-key section) key
                        (eglot-trx-docview--section-note section) nil)
                (setf (eglot-trx-docview--section-status section) 'empty
                      (eglot-trx-docview--section-note section) "none here")))
          (error
           (setf (eglot-trx-docview--section-status section) 'error
                 (eglot-trx-docview--section-note section)
                 (eglot-trx-docview--error-note (error-message-string err))))))
      (eglot-trx-docview--redraw view))))

;;;; Drawing

(defun eglot-trx-docview--want (section now)
  "Return how SECTION should be drawn at time NOW.
The value is (HEADER BODY DIMMED), or nil to hide the section."
  (let* ((source (eglot-trx-docview--source
                  (eglot-trx-docview--section-source section)))
         (status (eglot-trx-docview--section-status section))
         (content (eglot-trx-docview--section-content section))
         (pending (eglot-trx-docview--section-pending section))
         (late (and pending
                    (>= (- now pending) eglot-trx-docview-dim-delay)))
         (note (cond (late (and content "updating…"))
                     ((memq status '(empty error))
                      (eglot-trx-docview--section-note section))))
         (header (concat
                  (propertize (eglot-trx-docview-source-title source)
                              'face 'eglot-trx-docview-section-header)
                  (when note
                    (propertize (concat "  (" note ")")
                                'face 'eglot-trx-docview-note)))))
    (cond
     ((null status) nil)
     ((eq status 'ok) (list header content late))
     ((eq status 'error) (list header content t))
     ((eq (eglot-trx-docview-source-empty-policy source) 'keep-dimmed)
      (and content (list header content t)))
     (t nil))))

(defun eglot-trx-docview--same-drawing-p (a b)
  "Return non-nil if drawings A and B agree."
  (or (and (null a) (null b))
      (and a b
           (string= (nth 0 a) (nth 0 b))
           (eq (nth 1 a) (nth 1 b))
           (eq (nth 2 a) (nth 2 b)))))

(defun eglot-trx-docview--region (name)
  "Return (BEG . END) of the section of source NAME, or nil."
  (when-let* ((beg (text-property-any (point-min) (point-max)
                                      'eglot-trx-docview-section name)))
    (cons beg (next-single-property-change beg 'eglot-trx-docview-section
                                           nil (point-max)))))

(defun eglot-trx-docview--insertion-point (view name)
  "Return where to insert the section of source NAME in VIEW's buffer."
  (or (cl-loop for later in (cdr (memq name (eglot-trx-docview--view-sources
                                             view)))
               for region = (eglot-trx-docview--region later)
               when region return (car region))
      (if-let* ((note (eglot-trx-docview--region :empty)))
          (car note)
        (point-max))))

(defun eglot-trx-docview--section-text (name drawing)
  "Return the text of the section of source NAME drawn as DRAWING."
  (pcase-let ((`(,header ,body ,dimmed) drawing))
    (when (and body dimmed)
      (setq body (copy-sequence body))
      (add-face-text-property 0 (length body) 'eglot-trx-docview-outdated
                              nil body))
    (propertize (concat header "\n"
                        (when body (concat (string-trim-right body) "\n"))
                        "\n")
                'eglot-trx-docview-section name)))

(defun eglot-trx-docview--replace-region (beg end text)
  "Replace BEG..END of the current buffer with TEXT.
Points and window starts outside the region stay on the same text, so
that replacing a section neither moves the cursor away nor scrolls."
  (let* ((windows (get-buffer-window-list nil nil t))
         (points (mapcar #'window-point windows))
         (starts (mapcar #'window-start windows))
         (opoint (point))
         (inhibit-read-only t))
    (goto-char beg)
    (delete-region beg end)
    (insert text)
    (let ((new-end (point)))
      (cl-flet ((adjust (pos)
                  (cond ((<= pos beg) pos)
                        ((>= pos end) (+ pos (- new-end end)))
                        (t (min pos new-end)))))
        (goto-char (adjust opoint))
        (cl-mapc (lambda (window pos start)
                   (set-window-point window (adjust pos))
                   (when (> start beg)
                     (set-window-start
                      window (save-excursion
                               (goto-char (adjust start))
                               (line-beginning-position))
                      t)))
                 windows points starts)))))

(defun eglot-trx-docview--empty-note (view)
  "Return the note for VIEW when no section shows anything, or nil."
  (let ((sections (eglot-trx-docview--view-sections view)))
    (unless (or (eglot-trx-docview--posframe-view-p view)
                (null (eglot-trx-docview--view-marker view))
                (cl-some #'eglot-trx-docview--section-drawn sections)
                (cl-some #'eglot-trx-docview--section-pending sections))
      (propertize (if sections "No documentation here.\n"
                    "No documentation sources for this buffer.\n")
                  'face 'eglot-trx-docview-note
                  'eglot-trx-docview-section :empty))))

(defun eglot-trx-docview--redraw (view)
  "Bring VIEW's buffer up to date, replacing only sections that changed."
  (with-current-buffer (eglot-trx-docview--view-buffer view)
    (let ((inhibit-read-only t)
          (now (float-time)))
      (dolist (section (eglot-trx-docview--view-sections view))
        (let ((want (eglot-trx-docview--want section now))
              (name (eglot-trx-docview--section-source section)))
          (unless (eglot-trx-docview--same-drawing-p
                   want (eglot-trx-docview--section-drawn section))
            (let* ((region (eglot-trx-docview--region name))
                   (beg (if region (car region)
                          (eglot-trx-docview--insertion-point view name))))
              (eglot-trx-docview--replace-region
               beg (if region (cdr region) beg)
               (if want (eglot-trx-docview--section-text name want) "")))
            (setf (eglot-trx-docview--section-drawn section) want))))
      (let ((note (eglot-trx-docview--empty-note view))
            (region (eglot-trx-docview--region :empty)))
        (unless (equal note (and region (buffer-substring (car region)
                                                          (cdr region))))
          (eglot-trx-docview--replace-region
           (if region (car region) (point-max))
           (if region (cdr region) (point-max))
           (or note ""))))
      (force-mode-line-update))
    (when (cl-some #'eglot-trx-docview--section-pending
                   (eglot-trx-docview--view-sections view))
      (eglot-trx-docview--schedule-dim view)))
  (when (eglot-trx-docview--posframe-view-p view)
    (eglot-trx-docview--posframe-update view)))

(defun eglot-trx-docview--header-line ()
  "Return the header line of the current view buffer."
  (when-let* ((view eglot-trx-docview--view))
    (concat
     (if (eglot-trx-docview--view-following view) "Following: " "Pinned: ")
     (or (eglot-trx-docview--describe-location view)
         (if (eglot-trx-docview--view-marker view) "(buffer killed)"
           "(nowhere yet)"))
     (when (cl-some (lambda (section)
                      (when-let* ((pending
                                   (eglot-trx-docview--section-pending section)))
                        (>= (- (float-time) pending)
                            eglot-trx-docview-dim-delay)))
                    (eglot-trx-docview--view-sections view))
       (propertize "  ·  updating" 'face 'eglot-trx-docview-note)))))

;;;; Posframe

(defun eglot-trx-docview--posframe-has-content-p (view)
  "Return non-nil if VIEW has something to show in its posframe."
  (let ((sections (eglot-trx-docview--view-sections view)))
    (and (cl-some #'eglot-trx-docview--section-drawn sections)
         (cl-notevery #'eglot-trx-docview--section-pending sections))))

(defun eglot-trx-docview--posframe-update (view)
  "Show or hide VIEW's posframe according to its state and point.
At point, the posframe shows only while the selected window shows the
view's location; elsewhere, whenever it has content."
  (let ((buffer (eglot-trx-docview--view-buffer view))
        (location (eglot-trx-docview--location-buffer view)))
    (if (and (eglot-trx-docview--view-active view)
             location
             (or eglot-trx-docview-posframe-poshandler
                 (eq (window-buffer (selected-window)) location))
             (eglot-trx-docview--posframe-has-content-p view))
        (with-selected-window (or (get-buffer-window location)
                                  (selected-window))
          (posframe-show
           buffer
           :position (marker-position (eglot-trx-docview--view-marker view))
           :poshandler eglot-trx-docview-posframe-poshandler
           :max-width eglot-trx-docview-posframe-max-width
           :max-height eglot-trx-docview-posframe-max-height
           :min-width 20
           :border-width eglot-trx-docview-posframe-border-width
           :border-color (face-foreground 'shadow nil t)
           :accept-focus nil
           :hidehandler (unless eglot-trx-docview-posframe-poshandler
                          #'posframe-hidehandler-when-buffer-switch)))
      (when (fboundp 'posframe-hide)
        (posframe-hide buffer)))))

;;;; Source buffers

(defvar-local eglot-trx-docview-location-function nil
  "Function giving the location of the documentation for point, or nil.
Called with no argument in a source buffer; returns a position, or nil
if there is no symbol here (the following view then stays where it
is).  Points with the same location are one: moving between them sends
no request.  If nil, the location is the start of the symbol at point.")

(defun eglot-trx-docview--location-at (&optional pos)
  "Return the documentation location of POS (default: point), or nil."
  (save-excursion
    (when pos (goto-char pos))
    (if eglot-trx-docview-location-function
        (funcall eglot-trx-docview-location-function)
      (car (bounds-of-thing-at-point 'symbol)))))

(defun eglot-trx-docview--post-command ()
  "Move the following view to the symbol at point.
Nothing happens unless the view is shown, the symbol is not the one
shown, or the buffer was edited."
  (setq eglot-trx-docview--last-buffer (current-buffer))
  (let ((view eglot-trx-docview--following))
    (when (eglot-trx-docview--shown-p view)
      (let* ((here (eq (eglot-trx-docview--location-buffer view)
                       (current-buffer)))
             (edited (not (eql (eglot-trx-docview--view-tick view)
                               (buffer-chars-modified-tick))))
             (location
              (or (eglot-trx-docview--location-at)
                  ;; Typing on after a symbol: postpone the requests
                  ;; about it that were not sent yet.
                  (and here edited
                       (cl-some #'eglot-trx-docview--section-timer
                                (eglot-trx-docview--view-sections view))
                       (marker-position
                        (eglot-trx-docview--view-marker view))))))
        (when (and location
                   (not (and here (not edited)
                             (= (eglot-trx-docview--view-marker view)
                                location))))
          (eglot-trx-docview--relocate view (current-buffer) location)))
      (when (eglot-trx-docview--posframe-view-p view)
        (if (or eglot-trx-docview-posframe-poshandler
                (eglot-trx-docview--location-at))
            (eglot-trx-docview--posframe-update view)
          (posframe-hide (eglot-trx-docview--view-buffer view)))))))

(defun eglot-trx-docview--after-change (&rest _)
  "Schedule a refresh of the pinned views located in this buffer."
  (dolist (view eglot-trx-docview--pinned)
    (when (eq (eglot-trx-docview--location-buffer view) (current-buffer))
      (when-let* ((timer (eglot-trx-docview--view-refresh-timer view)))
        (cancel-timer timer))
      (setf (eglot-trx-docview--view-refresh-timer view)
            (run-with-timer
             ;; See `eglot-trx-docview--unsent-delay'.
             (max eglot-trx-docview-pinned-refresh-delay
                  (if (eglot-managed-p) eglot-send-changes-idle-time 0))
             nil
             (lambda ()
               (setf (eglot-trx-docview--view-refresh-timer view) nil)
               (when (eglot-trx-docview--live-p view)
                 (eglot-trx-docview--schedule-all view t))))))))

(defvar-keymap eglot-trx-docview-mode-map
  :doc "Keymap for `eglot-trx-docview-mode'.
Empty; the commands are in `eglot-trx-command-map'.")

;;;###autoload
(define-minor-mode eglot-trx-docview-mode
  "Show the documentation of the symbol at point in a documentation view.

The following view shows the documentation of the symbol at point in
the most recently used buffer where this mode is on, while it is
displayed; `eglot-trx-docview-toggle' displays and hides it.  Pin it
to keep one symbol's documentation in view.  The sections shown are
given by `eglot-trx-docview-sources-alist'.

\\{eglot-trx-docview-mode-map}"
  :lighter nil
  :group 'eglot-trx-docview
  (if eglot-trx-docview-mode
      (progn
        (add-hook 'post-command-hook #'eglot-trx-docview--post-command nil t)
        (add-hook 'after-change-functions #'eglot-trx-docview--after-change
                  nil t)
        (setq eglot-trx-docview--last-buffer (current-buffer)))
    (remove-hook 'post-command-hook #'eglot-trx-docview--post-command t)
    (remove-hook 'after-change-functions #'eglot-trx-docview--after-change t)))

(eglot-trx-define-extension docview
  "Documentation view following point (`eglot-trx-docview-toggle')."
  :enable (lambda () (eglot-trx-docview-mode 1))
  :disable (lambda () (eglot-trx-docview-mode -1)))

;;;; Windows

(defun eglot-trx-docview--fresh-slot (side)
  "Return a side-window slot on SIDE after every slot in use."
  (1+ (apply #'max 0
             (cl-loop for window in (window-list nil 'nomini)
                      when (eq (window-parameter window 'window-side) side)
                      collect (or (window-parameter window 'window-slot) 0)))))

(defun eglot-trx-docview--display-pinned (buffer)
  "Display the pinned view BUFFER in a side-window slot of its own."
  (let* ((action eglot-trx-docview-pinned-display-buffer-action)
         (side (alist-get 'side (cdr action) 'bottom)))
    (display-buffer buffer
                    (cons (car action)
                          (cons (cons 'slot
                                      (eglot-trx-docview--fresh-slot side))
                                (cdr action))))))

(defun eglot-trx-docview--vacate-slot (buffer)
  "Move the side windows showing BUFFER to slots of their own."
  (dolist (window (get-buffer-window-list buffer nil t))
    (when-let* ((side (window-parameter window 'window-side)))
      (set-window-parameter window 'window-slot
                            (eglot-trx-docview--fresh-slot side)))))

(defun eglot-trx-docview--hide (view)
  "Hide VIEW, keeping its buffer."
  (if (eglot-trx-docview--posframe-view-p view)
      (progn (setf (eglot-trx-docview--view-active view) nil)
             (when (fboundp 'posframe-hide)
               (posframe-hide (eglot-trx-docview--view-buffer view))))
    (dolist (window (get-buffer-window-list
                     (eglot-trx-docview--view-buffer view) nil t))
      (quit-restore-window window))))

;;;; Commands

(defun eglot-trx-docview--source-buffer ()
  "Return the source buffer that commands invoked here should act on."
  (cond (eglot-trx-docview-mode (current-buffer))
        ((and eglot-trx-docview--view
              (eglot-trx-docview--location-buffer eglot-trx-docview--view)))
        ((buffer-live-p eglot-trx-docview--last-buffer)
         eglot-trx-docview--last-buffer)
        (t (user-error "No buffer with `eglot-trx-docview-mode'"))))

(defun eglot-trx-docview--source-point (buffer)
  "Return the location of point in source BUFFER, seen from its window.
If there is no symbol at point, return point."
  (with-current-buffer buffer
    (let ((pos (if-let* ((window (get-buffer-window buffer)))
                   (window-point window)
                 (point))))
      (or (eglot-trx-docview--location-at pos) pos))))

;;;###autoload
(defun eglot-trx-docview-display ()
  "Display the following view, showing the documentation at point.
Turn on `eglot-trx-docview-mode' in the current buffer if needed."
  (interactive)
  (when (and (not eglot-trx-docview-mode)
             (not eglot-trx-docview--view))
    (eglot-trx-docview-mode 1))
  (let* ((buffer (eglot-trx-docview--source-buffer))
         (view (eglot-trx-docview--following-view)))
    (if (eglot-trx-docview--posframe-view-p view)
        (setf (eglot-trx-docview--view-active view) t)
      (display-buffer (eglot-trx-docview--view-buffer view)
                      eglot-trx-docview-display-buffer-action))
    (eglot-trx-docview--relocate view buffer
                                 (eglot-trx-docview--source-point buffer))
    (eglot-trx-docview--schedule-all view t)
    (eglot-trx-docview--redraw view)))

(defvar eglot-trx-docview--hidden-pinned nil
  "The pinned views that `eglot-trx-docview-toggle' last hid.")

;;;###autoload
(defun eglot-trx-docview-toggle ()
  "Hide every documentation view, or, if none is shown, show them again.
Hiding keeps the views' buffers.  Showing displays the following view,
brought up to date with point, and the pinned views that were hidden."
  (interactive)
  (let ((shown (cl-remove-if-not
                #'eglot-trx-docview--shown-p
                (cons eglot-trx-docview--following
                      eglot-trx-docview--pinned))))
    (if shown
        (progn
          (setq eglot-trx-docview--hidden-pinned
                (remq eglot-trx-docview--following shown))
          (mapc #'eglot-trx-docview--hide shown))
      (eglot-trx-docview-display)
      (dolist (view (reverse eglot-trx-docview--hidden-pinned))
        (when (and (eglot-trx-docview--live-p view)
                   (memq view eglot-trx-docview--pinned))
          (eglot-trx-docview--display-pinned
           (eglot-trx-docview--view-buffer view))))
      (setq eglot-trx-docview--hidden-pinned nil))))

(defun eglot-trx-docview--pinned-name (view)
  "Return a buffer name for the pinned VIEW."
  (format "*eglot-trx-docs: %s*"
          (or (eglot-trx-docview--describe-location view) "nowhere")))

;;;###autoload
(defun eglot-trx-docview-pin ()
  "Pin the following view, or, if there is none, display one.
Pinning freezes the following view at its symbol: moving point no
longer changes it, while edits to its buffer update it.  Use
\\[eglot-trx-docview-pin-copy] instead to keep a following view too."
  (interactive)
  (let ((view eglot-trx-docview--following))
    (if (not (eglot-trx-docview--live-p view))
        (eglot-trx-docview-display)
      (if (eglot-trx-docview--posframe-view-p view)
          ;; A posframe cannot be pinned in place: copy it to a window.
          (progn
            (when-let* ((buffer (eglot-trx-docview--location-buffer view)))
              (eglot-trx-docview--pin-copy
               buffer (marker-position (eglot-trx-docview--view-marker view))
               view))
            (eglot-trx-docview--hide view))
        (setf (eglot-trx-docview--view-following view) nil)
        (setq eglot-trx-docview--following nil)
        (push view eglot-trx-docview--pinned)
        (eglot-trx-docview--vacate-slot (eglot-trx-docview--view-buffer view))
        (with-current-buffer (eglot-trx-docview--view-buffer view)
          (rename-buffer (eglot-trx-docview--pinned-name view) t)
          (force-mode-line-update)))
      (message "Pinned; %s shows the documentation at point again"
               (substitute-command-keys "\\[eglot-trx-docview-pin]")))))

;;;###autoload
(defun eglot-trx-docview-pin-copy ()
  "Open a new pinned view; the following view keeps following.
From a source buffer, the new view is at the symbol at point; from a
view, at that view's location."
  (interactive)
  (let* ((from eglot-trx-docview--view)
         (buffer (eglot-trx-docview--source-buffer)))
    (eglot-trx-docview--pin-copy
     buffer
     (if (and from (eglot-trx-docview--view-marker from))
         (marker-position (eglot-trx-docview--view-marker from))
       (eglot-trx-docview--source-point buffer))
     (or from eglot-trx-docview--following))))

(defun eglot-trx-docview--pin-copy (buffer pos template)
  "Open a new pinned view at POS in BUFFER.
If the view TEMPLATE is up to date there, copy its sections."
  (let ((view (eglot-trx-docview--create-view "*eglot-trx-docs: pinned*"
                                              nil 'window)))
    (setf (eglot-trx-docview--view-marker view)
          (with-current-buffer buffer (copy-marker pos))
          (eglot-trx-docview--view-tick view)
          (with-current-buffer buffer (buffer-chars-modified-tick)))
    (eglot-trx-docview--set-sources view (with-current-buffer buffer
                                           (eglot-trx-docview--buffer-sources)))
    (if (and (eglot-trx-docview--live-p template)
             (eq (eglot-trx-docview--location-buffer template) buffer)
             (eql (marker-position (eglot-trx-docview--view-marker template))
                  pos)
             (equal (eglot-trx-docview--view-sources template)
                    (eglot-trx-docview--view-sources view))
             (not (cl-some #'eglot-trx-docview--section-pending
                           (eglot-trx-docview--view-sections template))))
        ;; Already up to date for this location: copy, do not ask again.
        (setf (eglot-trx-docview--view-sections view)
              (mapcar (lambda (section)
                        (let ((copy (eglot-trx-docview--copy-section section)))
                          (setf (eglot-trx-docview--section-timer copy) nil
                                (eglot-trx-docview--section-cancel copy) nil
                                (eglot-trx-docview--section-drawn copy) nil)
                          copy))
                      (eglot-trx-docview--view-sections template)))
      (eglot-trx-docview--schedule-all view t))
    (with-current-buffer (eglot-trx-docview--view-buffer view)
      (rename-buffer (eglot-trx-docview--pinned-name view) t))
    (eglot-trx-docview--redraw view)
    (eglot-trx-docview--display-pinned (eglot-trx-docview--view-buffer view))))

(defun eglot-trx-docview-follow ()
  "Make the current pinned view follow point again.
If there already is a following view, close this one and show that."
  (interactive)
  (let ((view (or eglot-trx-docview--view
                  (user-error "Not in a documentation view"))))
    (cond
     ((eglot-trx-docview--view-following view)
      (message "Already following"))
     ((eglot-trx-docview--live-p eglot-trx-docview--following)
      (let ((following (eglot-trx-docview--view-buffer
                        eglot-trx-docview--following)))
        (if (eglot-trx-docview--posframe-view-p eglot-trx-docview--following)
            (setf (eglot-trx-docview--view-active eglot-trx-docview--following)
                  t)
          (unless (get-buffer-window following t)
            (set-window-buffer (selected-window) following)))
        (kill-buffer (eglot-trx-docview--view-buffer view))))
     (t
      (let ((buffer (if (buffer-live-p eglot-trx-docview--last-buffer)
                        eglot-trx-docview--last-buffer
                      (eglot-trx-docview--source-buffer))))
        (setq eglot-trx-docview--pinned (delq view eglot-trx-docview--pinned)
              eglot-trx-docview--following view)
        (setf (eglot-trx-docview--view-following view) t)
        (rename-buffer "*eglot-trx-docs*" t)
        (eglot-trx-docview--relocate view buffer
                                     (eglot-trx-docview--source-point buffer))
        (eglot-trx-docview--schedule-all view t))))))

(defun eglot-trx-docview-refresh ()
  "Query and render every section of the current view again."
  (interactive)
  (let ((view (or eglot-trx-docview--view
                  (user-error "Not in a documentation view"))))
    (dolist (section (eglot-trx-docview--view-sections view))
      (setf (eglot-trx-docview--section-key section) nil))
    (eglot-trx-docview--schedule-all view t)))

(defun eglot-trx-docview-goto-location ()
  "Jump to the location of the current view."
  (interactive)
  (let* ((view (or eglot-trx-docview--view
                   (user-error "Not in a documentation view")))
         (buffer (or (eglot-trx-docview--location-buffer view)
                     (user-error "The view's buffer was killed")))
         (pos (marker-position (eglot-trx-docview--view-marker view))))
    (pop-to-buffer buffer)
    (goto-char pos)))

(defun eglot-trx-docview-pin-dwim ()
  "In a following view, pin it; in a pinned view, follow point again."
  (interactive)
  (if (and eglot-trx-docview--view
           (not (eglot-trx-docview--view-following eglot-trx-docview--view)))
      (eglot-trx-docview-follow)
    (eglot-trx-docview-pin)))

(defvar-keymap eglot-trx-docview-view-mode-map
  :doc "Keymap for `eglot-trx-docview-view-mode'."
  :parent special-mode-map
  "p" #'eglot-trx-docview-pin-dwim
  "P" #'eglot-trx-docview-pin-copy
  "u" #'eglot-trx-docview-follow
  "g" #'eglot-trx-docview-refresh
  "TAB" #'forward-button
  "<backtab>" #'backward-button
  "RET" #'eglot-trx-docview-goto-location)

(define-derived-mode eglot-trx-docview-view-mode special-mode "Docs"
  "Major mode of documentation views; see `eglot-trx-docview-mode'.

\\{eglot-trx-docview-view-mode-map}"
  :group 'eglot-trx-docview
  (setq-local header-line-format '(:eval (eglot-trx-docview--header-line)))
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local revert-buffer-function
              (lambda (&rest _) (eglot-trx-docview-refresh)))
  (buffer-disable-undo))

;;;; Fetching

(defvar eglot-trx-docview--cache nil
  "The cache of fetched documents, an `eglot-trx-cache', or nil.
Created when first needed, per `eglot-trx-docview-cache-backend'.
Keys are URLs without fragment; values are (ok . BODY) or
\(error . MESSAGE).")

(defvar eglot-trx-docview--cache-settings nil
  "The backend and file `eglot-trx-docview--cache' was created with.")

(defun eglot-trx-docview--cache-store ()
  "Return the cache of fetched documents, creating it if needed.
It is created again if the backend or file setting changed."
  (let ((settings (list eglot-trx-docview-cache-backend
                        eglot-trx-docview-cache-file)))
    (unless (and eglot-trx-docview--cache
                 (or (null eglot-trx-docview--cache-settings)
                     (equal settings eglot-trx-docview--cache-settings)))
      (when eglot-trx-docview--cache
        (eglot-trx-cache-close eglot-trx-docview--cache))
      (setq eglot-trx-docview--cache
            (eglot-trx-cache-create eglot-trx-docview-cache-backend
                                    eglot-trx-docview-cache-file)
            eglot-trx-docview--cache-settings settings))
    eglot-trx-docview--cache))

(defvar eglot-trx-docview--fontified (make-hash-table :test #'equal)
  "Fontified code by (MODE . CODE); the value is nil if that failed.")

(defconst eglot-trx-docview--parsed-max 4
  "The most parsed pages kept in `eglot-trx-docview--parsed'.
Parsed pages take several times the memory of their HTML.")

(defvar eglot-trx-docview--parsed nil
  "The pages parsed most recently, most recent first.
Each element is (KEY HTML . DOM), for `eglot-trx-docview-parse-html'.")

(defun eglot-trx-docview-clear-cache ()
  "Forget the fetched documents and failures, to fetch them again.
Also forget the fontified code examples and parsed pages."
  (interactive)
  (eglot-trx-cache-clear (eglot-trx-docview--cache-store))
  (clrhash eglot-trx-docview--fontified)
  (setq eglot-trx-docview--parsed nil)
  (message "Documentation cache cleared"))

(defvar eglot-trx-docview--inflight (make-hash-table :test #'equal)
  "Fetches in progress: URL to (CANCEL . WAITERS).
CANCEL aborts the fetch; each waiter is a cell (DONE) holding a
callback.  Requests for a URL being fetched wait for that fetch.")

(defun eglot-trx-docview--strip-fragment (url)
  "Return URL without its fragment."
  (substring url 0 (string-search "#" url)))

(defun eglot-trx-docview-url-fragment (url)
  "Return the fragment of URL, or nil."
  (when-let* ((i (string-search "#" url)))
    (url-unhex-string (substring url (1+ i)))))

(defun eglot-trx-docview--http-result (status)
  "Return (ok . BODY) or (error . MESSAGE) for the current url buffer.
STATUS is as passed to `url-retrieve' callbacks."
  (let ((code (bound-and-true-p url-http-response-status)))
    (cond
     ((plist-get status :error)
      (cons 'error (format "%s" (or (and code (format "HTTP %s" code))
                                    (cadr (plist-get status :error))))))
     ((not (eql code 200)) (cons 'error (format "HTTP %s" code)))
     (t
      (goto-char (point-min))
      (if (not (re-search-forward "\r?\n\r?\n" nil t))
          (cons 'error "malformed response")
        (cons 'ok (decode-coding-string
                   (buffer-substring-no-properties (point) (point-max))
                   'utf-8)))))))

(defun eglot-trx-docview--finish (url status data)
  "Record the result STATUS and DATA of fetching URL; tell its waiters."
  (when-let* ((entry (gethash url eglot-trx-docview--inflight)))
    (remhash url eglot-trx-docview--inflight)
    (eglot-trx-cache-put (eglot-trx-docview--cache-store) url (cons status data)
                         (if (eq status 'ok)
                             eglot-trx-docview-cache-ttl
                           eglot-trx-docview-failure-ttl))
    (dolist (waiter (reverse (cdr entry)))
      (with-demoted-errors "eglot-trx-docview: %S"
        (funcall (car waiter) status data)))))

(defun eglot-trx-docview--retrieve (url)
  "Start fetching URL, to end with `eglot-trx-docview--finish'.
Return a function that aborts the fetch."
  (let* ((alive t)
         (buffer
          (condition-case err
              (url-retrieve
               url
               (lambda (status)
                 (let ((result (eglot-trx-docview--http-result status)))
                   (kill-buffer (current-buffer))
                   (when alive
                     (setq alive nil)
                     (eglot-trx-docview--finish url (car result)
                                                (cdr result)))))
               nil t t)
            (error (setq alive nil)
                   (eglot-trx-docview--finish url 'error
                                              (error-message-string err))
                   nil))))
    (lambda ()
      (when alive
        (setq alive nil)
        (when (buffer-live-p buffer)
          (when-let* ((proc (get-buffer-process buffer)))
            (delete-process proc))
          (kill-buffer buffer))))))

(defun eglot-trx-docview--unwait (url waiter)
  "Stop WAITER from waiting for URL; abort the fetch if none waits."
  (when-let* ((entry (gethash url eglot-trx-docview--inflight))
              ((memq waiter (cdr entry))))
    (setcdr entry (delq waiter (cdr entry)))
    (unless (cdr entry)
      (remhash url eglot-trx-docview--inflight)
      (when (car entry) (funcall (car entry))))))

(defun eglot-trx-docview-fetch (url done)
  "Fetch URL asynchronously, then call DONE with STATUS and DATA.
STATUS is `ok', DATA the body as a string, or `error', DATA a message.

file: URLs are read at once.  Other URLs are looked up in the cache:
bodies are kept for `eglot-trx-docview-cache-ttl' seconds, failures
for `eglot-trx-docview-failure-ttl' seconds, during which they are
not fetched again.  On a miss, without `eglot-trx-docview-network',
DONE gets `ok' and nil; otherwise the URL is fetched, once for all
the requests made for it meanwhile.  Return a function that cancels
this request, or nil."
  (let ((key (eglot-trx-docview--strip-fragment url)))
    (if (string-prefix-p "file:" key)
        (let ((file (eglot-uri-to-path key)))
          (if (file-readable-p file)
              (funcall done 'ok (with-temp-buffer
                                  (insert-file-contents file)
                                  (buffer-string)))
            (funcall done 'error (format "cannot read %s" file)))
          nil)
      (if-let* ((hit (eglot-trx-cache-get (eglot-trx-docview--cache-store)
                                          key)))
          (progn (funcall done (car hit) (cdr hit)) nil)
        (if (not eglot-trx-docview-network)
            (progn (funcall done 'ok nil) nil)
          (let ((waiter (list done))
                (entry (gethash key eglot-trx-docview--inflight)))
            (if entry
                (setcdr entry (cons waiter (cdr entry)))
              (setq entry (list nil waiter))
              (puthash key entry eglot-trx-docview--inflight)
              (let ((cancel (eglot-trx-docview--retrieve key)))
                ;; Unless it already failed, synchronously.
                (when (eq entry (gethash key eglot-trx-docview--inflight))
                  (setcar entry cancel))))
            (lambda () (eglot-trx-docview--unwait key waiter))))))))

;;;; Rendering

(defvar eglot-trx-docview--fontify-buffers nil
  "Hidden buffers for fontifying code: an alist (MODE . BUFFER).
Each buffer is in its major MODE, set up once.")

(defconst eglot-trx-docview--fontified-max 128
  "The most fontified code strings kept in `eglot-trx-docview--fontified'.")

(defun eglot-trx-docview--fontify-buffer (mode)
  "Return the hidden buffer for fontifying code in major MODE."
  (let ((buffer (alist-get mode eglot-trx-docview--fontify-buffers)))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer
                    (format " *eglot-trx-docview-fontify %s*" mode) t))
      (condition-case err
          (with-current-buffer buffer
            (delay-mode-hooks (funcall mode)))
        (error (kill-buffer buffer)
               (signal (car err) (cdr err))))
      (setf (alist-get mode eglot-trx-docview--fontify-buffers) buffer))
    buffer))

(defun eglot-trx-docview--fontify (code mode)
  "Return CODE fontified by major MODE, or nil if that fails.
The result is cached, and one buffer per mode is reused."
  (let* ((key (cons mode code))
         (known (gethash key eglot-trx-docview--fontified 'unknown)))
    (if (not (eq known 'unknown))
        known
      (let ((result
             (ignore-errors
               (with-current-buffer (eglot-trx-docview--fontify-buffer mode)
                 (let ((inhibit-read-only t))
                   (erase-buffer)
                   (insert code)
                   (font-lock-ensure)
                   (prog1 (buffer-string)
                     (erase-buffer)))))))
        (when (>= (hash-table-count eglot-trx-docview--fontified)
                  eglot-trx-docview--fontified-max)
          (clrhash eglot-trx-docview--fontified))
        (puthash key result eglot-trx-docview--fontified)
        result))))

(defun eglot-trx-docview--pre-language (dom)
  "Return the language of the code block DOM, a string, or nil."
  (or (dom-attr dom 'data-language)
      (when-let* ((class (or (dom-attr dom 'class)
                             (dom-attr (car (dom-by-tag dom 'code)) 'class))))
        (and (string-match
              (concat "\\(?:\\`\\|[ -]\\)"
                      "\\(rust\\|python\\|py\\|java\\|javascript\\|[mc]?js"
                      "\\|typescript\\|ts\\)\\(?:\\'\\| \\)")
              class)
             (match-string 1 class)))))

(defun eglot-trx-docview--language-mode-p (lang mode)
  "Non-nil if major MODE suits code in language LANG, a string.
TypeScript modes suit JavaScript, a subset of TypeScript."
  (let ((lang (pcase lang
                ("py" "python")
                ((or "javascript" "mjs" "cjs") "js")
                ("ts" "typescript")
                (_ lang)))
        (name (symbol-name mode)))
    (if (equal lang "js")
        (string-match-p "\\`\\(?:js[-2]\\|rjsx-\\|typescript-\\|tsx-\\)" name)
      (string-match-p (regexp-quote lang) name))))

(defun eglot-trx-docview--shr-pre (dom)
  "Render the code block DOM, fontified like the source buffer if apt."
  (let* ((lang (eglot-trx-docview--pre-language dom))
         (mode eglot-trx-docview--code-mode)
         (code (and lang mode
                    (eglot-trx-docview--language-mode-p lang mode)
                    (eglot-trx-docview--fontify
                     (string-trim-right (dom-inner-text dom)) mode))))
    (if (not code)
        (shr-tag-pre dom)
      (shr-ensure-newline)
      (insert code)
      (shr-ensure-newline))))

(defun eglot-trx-docview-render-html (dom &optional base)
  "Return DOM rendered by shr as a string, filled to the view's width.
Relative links resolve against the URL BASE."
  (let ((mode (or eglot-trx-docview--code-mode major-mode)))
    (with-temp-buffer
      (let ((shr-width eglot-trx-docview-fill-width)
            (shr-max-width nil)
            (shr-use-fonts nil)
            (shr-use-colors nil)
            (shr-inhibit-images t)
            (eglot-trx-docview--code-mode mode)
            (shr-external-rendering-functions
             (cons '(pre . eglot-trx-docview--shr-pre)
                   shr-external-rendering-functions)))
        (shr-insert-document
         (if base
             (dom-node 'div nil (dom-node 'base `((href . ,base))) dom)
           dom)))
      (string-trim (buffer-string)))))

(defun eglot-trx-docview--remember-parsed (entry)
  "Put ENTRY first in `eglot-trx-docview--parsed', replacing that of its key."
  (setq eglot-trx-docview--parsed
        (take eglot-trx-docview--parsed-max
              (cons entry (delq (assoc (car entry) eglot-trx-docview--parsed)
                                eglot-trx-docview--parsed)))))

(defun eglot-trx-docview-parse-html (html key extract done)
  "Parse the string HTML in a sandboxed process, then call DONE.
DONE gets STATUS and DATA, like that of a source's `:request': `ok' and
the value of the function EXTRACT called with the DOM, which it may
modify, or `error' and a message, if parsing or EXTRACT fails.

If KEY (such as the page's URL) is non-nil, the DOM is cached: the
last few pages parsed with a key are kept, and parsed again only when
their HTML changes; DONE is called at once with a cached DOM.

Return a function that cancels the request, or nil."
  (let ((alive t)
        (cached (and key (assoc key eglot-trx-docview--parsed))))
    (cl-flet ((finish (dom)
                (pcase-let ((`(,status . ,data)
                             (condition-case err
                                 (cons 'ok (funcall extract dom))
                               (error (cons 'error (error-message-string err))))))
                  (funcall done status data))))
      (if (and cached (equal (cadr cached) html))
          (progn
            (eglot-trx-docview--remember-parsed cached)
            (finish (copy-tree (cddr cached)))
            nil)
        (let ((withdraw
               (eglot-trx-sandbox-parse-html
                html
                (lambda (status data)
                  ;; Even if cancelled: point is likely to come back to
                  ;; this page.
                  (when (and key (eq status 'ok))
                    (eglot-trx-docview--remember-parsed
                     (cons key (cons html data)))
                    (when alive (setq data (copy-tree data))))
                  (when alive
                    (if (eq status 'ok)
                        (finish data)
                      (funcall done status data)))))))
          (lambda ()
            (setq alive nil)
            (funcall withdraw)))))))

(defun eglot-trx-docview-then (first then)
  "Do an asynchronous FIRST, THEN another; return a canceller of both.
FIRST is called with a callback, and THEN with what the callback gets.
Both return a function that cancels what they do, or nil."
  (let* ((alive t)
         (inner nil)
         (outer (funcall first (lambda (&rest args)
                                 (when alive
                                   (setq inner (apply then args)))))))
    (lambda ()
      (setq alive nil)
      (when outer (funcall outer))
      (when inner (funcall inner)))))

(defun eglot-trx-docview-render-markdown (markdown)
  "Return the string MARKDOWN rendered as Eglot renders hover text."
  (eglot--format-markup (list :kind "markdown" :value markdown)))

(defun eglot-trx-docview--parents (dom node)
  "Return the ancestors of NODE in DOM, nearest first."
  (let (parents)
    (while (setq node (dom-parent dom node))
      (push node parents))
    (nreverse parents)))

(defun eglot-trx-docview--heading-level (node)
  "Return the level of heading NODE (1-6), or nil if not a heading."
  (and (consp node)
       (memq (dom-tag node) '(h1 h2 h3 h4 h5 h6))
       (- (aref (symbol-name (dom-tag node)) 1) ?0)))

(defun eglot-trx-docview-anchor-block (dom id)
  "Return the part of DOM documenting the element with ID, or nil.
The element's block is: for a `dt', its `dl'; for an element in a
`summary', the summary; for anything inside a `details', the details.
If the block is a heading or a `summary' or `dl' outside `details', its
following siblings up to the next such element are included, since
that is where their documentation is."
  (when-let* ((node (car (dom-search dom (lambda (n)
                                           (equal (dom-attr n 'id) id))))))
    (let* ((parents (eglot-trx-docview--parents dom node))
           (block (cond ((eq (dom-tag node) 'dt)
                         (or (car parents) node))
                        ((eq (dom-tag (car parents)) 'summary)
                         (car parents))
                        ((and (memq (dom-tag node) '(a span code))
                              (eglot-trx-docview--heading-level (car parents)))
                         (car parents))
                        (t node)))
           (block-parent (dom-parent dom block)))
      (if (eq (dom-tag block-parent) 'details)
          block-parent
        (let ((level (eglot-trx-docview--heading-level block))
              (tag (dom-tag block)))
          (if (not (or level (memq tag '(summary section))))
              block
            (let ((siblings (cdr (memq block (dom-children block-parent))))
                  (taken (list block)))
              (cl-loop for sib in siblings
                       until (and (consp sib)
                                  (or (eq (dom-tag sib) tag)
                                      (when-let* ((l (eglot-trx-docview--heading-level
                                                      sib)))
                                        (and level (<= l level)))))
                       do (push sib taken))
              (apply #'dom-node 'div nil (nreverse taken)))))))))

(defun eglot-trx-docview-rustdoc-top (dom)
  "Return the heading, declaration and top documentation of rustdoc DOM.
Return nil if DOM is not a rustdoc page with top documentation."
  (when-let* ((top (car (dom-by-class dom "\\(?:\\`\\| \\)top-doc\\(?:\\'\\| \\)"))))
    (let ((heading (car (dom-by-tag (car (dom-by-class dom "main-heading"))
                                    'h1)))
          (decl (car (dom-by-class dom "item-decl")))
          (doc (car (dom-by-class top "\\`docblock\\'"))))
      (apply #'dom-node 'div nil (delq nil (list heading decl doc))))))

(defun eglot-trx-docview-page-top (dom)
  "Return the beginning of page DOM, up to its first `h2', or nil.
That is the description of the page's item in DevDocs pages."
  (let* ((body (or (car (dom-by-tag dom 'body)) dom))
         (top (cl-loop for child in (dom-children body)
                       until (and (consp child)
                                  (memq (dom-tag child) '(h2 section)))
                       collect child)))
    (when (cl-some #'consp top)
      (apply #'dom-node 'div nil top))))

(defconst eglot-trx-docview--prune-classes
  '("rightside" "anchor" "doc-anchor" "hideme" "src" "since" "srclink"
    "tooltip")
  "Classes of rustdoc and DevDocs widgets that are noise in text.")

(defun eglot-trx-docview-remove-nodes (dom predicate)
  "Remove the elements of DOM satisfying PREDICATE, in place.
PREDICATE is called with each element below DOM, before anything
inside that element is removed, but not with those inside removed
elements.  DOM itself is always kept.  Return DOM.

Unlike calling `dom-remove-node' for each element, which searches DOM
from the top every time, this traverses DOM once."
  (let ((stack (list dom)))
    (while stack
      (let ((node (pop stack)))
        (when (cdr node)
          (setcdr (cdr node)
                  (cl-delete-if (lambda (child)
                                  (and (consp child)
                                       (funcall predicate child)))
                                (cddr node)))
          (dolist (child (cddr node))
            (when (consp child) (push child stack))))))
    dom))

(defun eglot-trx-docview-prune (dom)
  "Remove widgets such as \"Source\" links from DOM, in place.
Return DOM."
  (eglot-trx-docview-remove-nodes
   dom
   (lambda (n)
     (or (memq (dom-tag n) '(button script style))
         (when-let* ((class (dom-attr n 'class)))
           (cl-intersection (split-string class)
                            eglot-trx-docview--prune-classes
                            :test #'equal))))))

;;;; The `lsp-hover' source

(eglot-trx-docview-define-source
 'lsp-hover
 :title "Hover"
 :order 10
 :delay 0.1
 :request (lambda (subject done)
            (funcall done 'ok (plist-get subject :hover))
            nil)
 :key (lambda (hover) (plist-get hover :contents))
 :render (lambda (hover)
           (let ((contents (plist-get hover :contents)))
             (unless (seq-empty-p contents)
               (eglot--hover-info contents)))))

(provide 'eglot-trx-docview)

(require 'eglot-trx-docview-devdocs)
(require 'eglot-trx-docview-rust)
(require 'eglot-trx-docview-python)
(require 'eglot-trx-docview-java)
(require 'eglot-trx-docview-javascript)
(require 'eglot-trx-docview-c)
(require 'eglot-trx-docview-go)

;;; eglot-trx-docview.el ends here
