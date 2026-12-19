;;; eglot-trx.el --- Unobtrusive extensions for Eglot  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tristan Ravitch

;; Author: Tristan Ravitch
;; Version: 0.1.0
;; Package-Requires: ((emacs "31.1") (eglot "1.24"))
;; Keywords: tools, languages
;; URL: https://github.com/travitch/eglot-trx.el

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

;; eglot-trx adds support for LSP features that Eglot does not use
;; itself (folding ranges, selection ranges, file-rename refactoring,
;; workspace diagnostics, diagnostic documentation links, ...) plus
;; language-server-specific extras.
;;
;; Nothing happens until you enable extensions for some major modes:
;;
;;   (use-package eglot-trx
;;     :after eglot
;;     :config
;;     (eglot-trx-enable '(python-mode python-ts-mode)
;;       'folding 'selection-range 'will-rename
;;       'workspace-diagnostics 'diagnostic-docs
;;       'ty/semantic-tokens 'ty/debug-info)
;;     (keymap-set eglot-mode-map "C-c e t" eglot-trx-command-map))
;;
;; Extensions are named by symbols.  Generic extensions have plain
;; names (`folding'); language-specific ones are prefixed by the
;; language server (`ty/semantic-tokens') and live in a separate file
;; (eglot-trx-ty.el) that is loaded on demand.
;;
;; An extension enabled for a mode is only activated in a buffer when
;; the buffer's server advertises the capability the extension needs
;; (respecting `eglot-ignored-server-capabilities') and, for
;; server-specific extensions, when the server's name matches.  Use
;; \\[eglot-trx-status] to see what is active in the current buffer.
;;
;; New extensions are declared with `eglot-trx-define-extension'.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'jsonrpc)
(require 'project)

(defgroup eglot-trx nil
  "Unobtrusive extensions for Eglot."
  :group 'eglot
  :prefix "eglot-trx-")

;;;; Extension registry

(cl-defstruct (eglot-trx-extension
               (:constructor eglot-trx--make-extension)
               (:copier nil))
  "An Eglot extension that can be enabled per major mode."
  (name nil :documentation "Symbol naming the extension.")
  (doc nil :documentation "One-line description.")
  (capability nil :documentation
              "List of keywords: a path into the server capabilities.
The extension is only activated in buffers whose server has it.  Nil
means no capability is required.")
  (servers nil :documentation
           "List of server names (LSP serverInfo name) the extension
works with, or nil for any server.")
  (setup nil :documentation
         "Function of no arguments run once, when the extension is
first enabled.  Use it for global configuration (advice, variables
that must be set before servers start).")
  (teardown nil :documentation
            "Function of no arguments undoing SETUP.  Run when
`eglot-trx-mode' is turned off.")
  (enable nil :documentation
          "Function of no arguments run in each managed buffer where
the extension becomes active.")
  (disable nil :documentation
           "Function of no arguments run in each buffer where the
extension stops being active.")
  (init-options nil :documentation
                "Function of one argument, a server about to be
initialized, returning a plist of initializationOptions to send it, or
nil.  Options the user configured take precedence."))

(defvar eglot-trx--extensions (make-hash-table :test #'eq)
  "Registered extensions, keyed by name.")

(defvar eglot-trx--setup-done nil
  "Names of extensions whose setup function has run.")

(defmacro eglot-trx-define-extension (name doc &rest props)
  "Define the eglot-trx extension NAME with description DOC.
PROPS is a plist; all values are evaluated:

  :capability  list of keywords, a path into the server capabilities
               that must be present for the extension to activate,
               e.g. \\='(:foldingRangeProvider).
  :servers     list of LSP server names (as reported in serverInfo)
               the extension supports; nil means any server.
  :setup       function run once, when the extension is first enabled.
  :teardown    function undoing :setup, run when `eglot-trx-mode' is
               turned off.
  :enable      function run in each buffer where the extension
               activates.
  :disable     function run in each buffer where it deactivates.
  :init-options
               function of a server returning a plist of LSP
               initializationOptions to add when the server starts,
               or nil.  Called for servers of the modes the extension
               is enabled for, before the server's name or
               capabilities are known (see `eglot-trx-server-command-p').
               Options the user configured win."
  (declare (indent 1) (doc-string 2))
  `(eglot-trx--register
    (eglot-trx--make-extension :name ',name :doc ,doc ,@props)))

(defun eglot-trx--register (ext)
  "Register extension EXT, replacing any previous definition."
  (puthash (eglot-trx-extension-name ext) ext eglot-trx--extensions)
  (eglot-trx-extension-name ext))

(defun eglot-trx--feature-for (name)
  "Return the feature that defines extension NAME.
Names of the form LANG/EXT are defined in eglot-trx-LANG."
  (let ((s (symbol-name name)))
    (if (string-match "\\`\\([^/]+\\)/" s)
        (intern (concat "eglot-trx-" (match-string 1 s)))
      'eglot-trx)))

(defun eglot-trx--extension (name &optional noerror)
  "Return the extension named NAME, loading its file if needed.
Signal an error if it does not exist, unless NOERROR."
  (or (gethash name eglot-trx--extensions)
      (progn (require (eglot-trx--feature-for name) nil t)
             (gethash name eglot-trx--extensions))
      (unless noerror
        (user-error "Unknown eglot-trx extension `%s'" name))))

;;;; User configuration

(defvar eglot-trx-mode) ; Defined below.

(defcustom eglot-trx-extensions nil
  "Which extensions are enabled for which major modes.
An alist of entries (MODES . EXTENSIONS).  MODES is a major mode
symbol, a list of them, or t for every mode; derived modes match
too.  EXTENSIONS is a list of extension names.

`eglot-trx-enable' is the convenient way to add entries."
  :type '(alist :key-type (choice (const :tag "All modes" t)
                                  (symbol :tag "Major mode")
                                  (repeat :tag "Major modes" symbol))
                :value-type (repeat (symbol :tag "Extension")))
  :set (lambda (sym val)
         (set-default-toplevel-value sym val)
         (when (bound-and-true-p eglot-trx-mode)
           (eglot-trx--refresh-all))))

(defun eglot-trx--mode-matches-p (modes mode)
  "Non-nil if MODE is, or derives from, one of MODES.
MODES is a symbol, a list of symbols or t."
  (or (eq modes t)
      (cl-some (lambda (m) (provided-mode-derived-p mode m))
               (ensure-list modes))))

(defun eglot-trx--extensions-for-modes (modes)
  "Return names of extensions enabled for any of MODES, in order."
  (let (names)
    (pcase-dolist (`(,entry-modes . ,exts) eglot-trx-extensions)
      (when (cl-some (lambda (m) (eglot-trx--mode-matches-p entry-modes m))
                     modes)
        (dolist (e exts) (cl-pushnew e names))))
    (nreverse names)))

;;;###autoload
(defun eglot-trx-enable (modes &rest extensions)
  "Enable EXTENSIONS for major modes MODES, and turn on `eglot-trx-mode'.
MODES is a major mode, a list of major modes, or t for all modes.
Derived modes are included, so `python-base-mode' covers both
`python-mode' and `python-ts-mode'.  EXTENSIONS are extension names
such as `folding' or `ty/semantic-tokens'.

Unknown extension names signal an error, so typos are caught at
startup."
  (dolist (e extensions) (eglot-trx--extension e))
  (let ((entry (assoc modes eglot-trx-extensions)))
    (if entry
        (dolist (e extensions)
          (unless (memq e (cdr entry))
            (setcdr entry (append (cdr entry) (list e)))))
      (setq eglot-trx-extensions
            (append eglot-trx-extensions (list (cons modes extensions))))))
  (if eglot-trx-mode
      (eglot-trx--refresh-all)
    (eglot-trx-mode 1)))

;;;; Server helpers

(defun eglot-trx-server-capable (server &rest feats)
  "Like `eglot-server-capable', but for SERVER rather than the buffer.
FEATS is a path of keywords into SERVER's capabilities.  Return the
capability value, t, or nil."
  (unless (cl-some (lambda (f) (memq f eglot-ignored-server-capabilities))
                   feats)
    (let ((caps (eglot--capabilities server)))
      (cl-loop for (feat . more) on feats
               for probe = (plist-member caps feat)
               if (or (not probe) (eq (cadr probe) :json-false))
               return nil
               else if (and more (not (listp (cadr probe))))
               return nil
               else if more do (setq caps (cadr probe))
               else return (or (cadr probe) t)))))

(defun eglot-trx-server-name (server)
  "Return the name SERVER reports in its serverInfo, or nil."
  (plist-get (eglot--server-info server) :name))

(defun eglot-trx--usable-p (ext server)
  "Non-nil if extension EXT can work with SERVER.
Return t, or a string explaining why not."
  (let ((servers (eglot-trx-extension-servers ext))
        (cap (eglot-trx-extension-capability ext)))
    (cond ((and servers
                (not (member (eglot-trx-server-name server) servers)))
           (format "needs server %s, have %s"
                   (string-join servers " or ")
                   (or (eglot-trx-server-name server) "unnamed server")))
          ((and cap (not (apply #'eglot-trx-server-capable server cap)))
           (format "server lacks capability %s"
                   (mapconcat #'symbol-name cap ".")))
          (t t))))

(defun eglot-trx-enabled-for-server-p (name server)
  "Non-nil if extension NAME is enabled and usable for SERVER.
This is for extensions that act on files rather than buffers: NAME
must be enabled for one of SERVER's major modes."
  (when-let* (((bound-and-true-p eglot-trx-mode))
              ((memq name (eglot-trx--extensions-for-modes
                           (eglot--major-modes server))))
              (ext (eglot-trx--extension name t)))
    (eq t (eglot-trx--usable-p ext server))))

(defun eglot-trx-server-command-p (server program)
  "Non-nil if SERVER's command line runs the executable PROGRAM.
Useful before initialization, when the server's name is not yet
known.  Matches PROGRAM anywhere in the command, so wrappers such as
\"uvx ty server\" are recognized."
  (when-let* ((proc (ignore-errors (jsonrpc--process server)))
              (cmd (process-command proc)))
    (cl-some (lambda (arg)
               (and (stringp arg)
                    (equal (file-name-nondirectory arg) program)))
             cmd)))

;;;; Initialization options

(defun eglot-trx--merge-init-options (base extra)
  "Merge plist EXTRA into the initializationOptions BASE.
Keys already in BASE are kept.  BASE may be a plist or Eglot's empty
JSON object; a non-empty hash table is returned unchanged."
  (cond ((null extra) base)
        ((and (hash-table-p base) (zerop (hash-table-count base))) extra)
        ((listp base)
         (let ((result (copy-sequence base)))
           (cl-loop for (k v) on extra by #'cddr
                    unless (plist-member result k)
                    do (setq result (plist-put result k v)))
           result))
        (t base)))

(cl-defmethod eglot-initialization-options :around (server)
  "Add initializationOptions from eglot-trx extensions enabled for SERVER."
  (let ((opts (cl-call-next-method)))
    (when (bound-and-true-p eglot-trx-mode)
      (dolist (name (eglot-trx--extensions-for-modes
                     (eglot--major-modes server)))
        (when-let* ((ext (eglot-trx--extension name t))
                    (fn (eglot-trx-extension-init-options ext)))
          (condition-case err
              (setq opts (eglot-trx--merge-init-options opts
                                                        (funcall fn server)))
            (error (display-warning
                    'eglot-trx
                    (format "Extension `%s' failed computing init options: %s"
                            name (error-message-string err))))))))
    opts))

;;;; Buffer activation

(defvar-local eglot-trx--active nil
  "Names of the extensions active in the current buffer.")

(defun eglot-trx-active-p (name)
  "Non-nil if extension NAME is active in the current buffer."
  (memq name eglot-trx--active))

(defun eglot-trx-require-active (name)
  "Signal a `user-error' unless extension NAME is active here."
  (unless (eglot-trx-active-p name)
    (user-error "Extension `%s' is not active in this buffer \
(see `eglot-trx-status')" name)))

(defun eglot-trx--call (ext slot)
  "Call function in SLOT of EXT, demoting errors to warnings.
Return non-nil on success."
  (let ((fn (funcall slot ext)))
    (condition-case err
        (progn (when fn (funcall fn)) t)
      (error
       (display-warning
        'eglot-trx
        (format "Extension `%s' failed in %s: %s"
                (eglot-trx-extension-name ext) (buffer-name)
                (error-message-string err)))
       nil))))

(defun eglot-trx--ensure-setup (ext)
  "Run EXT's setup function unless it already ran."
  (let ((name (eglot-trx-extension-name ext)))
    (unless (memq name eglot-trx--setup-done)
      (when (eglot-trx--call ext #'eglot-trx-extension-setup)
        (push name eglot-trx--setup-done)))))

(defun eglot-trx--activate ()
  "Activate the extensions enabled for the current buffer."
  (when-let* ((server (eglot-current-server)))
    (dolist (name (eglot-trx--extensions-for-modes (list major-mode)))
      (when-let* ((ext (eglot-trx--extension name t)))
        (unless (eglot-trx-active-p name)
          (eglot-trx--ensure-setup ext)
          (when (eq t (eglot-trx--usable-p ext server))
            ;; Active while its enable function runs, so that the
            ;; function can use code checking `eglot-trx-active-p'.
            (push name eglot-trx--active)
            (unless (eglot-trx--call ext #'eglot-trx-extension-enable)
              (setq eglot-trx--active (delq name eglot-trx--active)))))))))

(defun eglot-trx--deactivate ()
  "Deactivate all extensions in the current buffer."
  (dolist (name eglot-trx--active)
    (when-let* ((ext (eglot-trx--extension name t)))
      (eglot-trx--call ext #'eglot-trx-extension-disable)))
  (setq eglot-trx--active nil))

(defun eglot-trx--managed-mode-hook ()
  "Activate or deactivate extensions as Eglot manages the buffer or not."
  (if (eglot-managed-p)
      (eglot-trx--activate)
    (eglot-trx--deactivate)))

(defun eglot-trx--managed-buffers ()
  "Return the live buffers Eglot currently manages."
  (cl-loop for b in (buffer-list)
           when (with-current-buffer b (eglot-managed-p))
           collect b))

(defun eglot-trx--refresh-all ()
  "Re-run activation in every managed buffer, e.g. after config changes."
  (dolist (b (eglot-trx--managed-buffers))
    (with-current-buffer b
      (eglot-trx--deactivate)
      (when eglot-trx-mode (eglot-trx--activate)))))

;;;###autoload
(define-minor-mode eglot-trx-mode
  "Global minor mode activating eglot-trx extensions in Eglot buffers.
Which extensions are used where is controlled by
`eglot-trx-extensions'; `eglot-trx-enable' turns this mode on."
  :global t
  :group 'eglot-trx
  (if eglot-trx-mode
      (progn
        (add-hook 'eglot-managed-mode-hook #'eglot-trx--managed-mode-hook)
        (pcase-dolist (`(,_ . ,exts) eglot-trx-extensions)
          (dolist (name exts)
            (when-let* ((ext (eglot-trx--extension name t)))
              (eglot-trx--ensure-setup ext))))
        (eglot-trx--refresh-all))
    (remove-hook 'eglot-managed-mode-hook #'eglot-trx--managed-mode-hook)
    (eglot-trx--refresh-all)
    (dolist (name eglot-trx--setup-done)
      (when-let* ((ext (eglot-trx--extension name t)))
        (eglot-trx--call ext #'eglot-trx-extension-teardown)))
    (setq eglot-trx--setup-done nil)))

;;;###autoload
(defun eglot-trx-status ()
  "Describe the eglot-trx extensions for the current buffer."
  (interactive)
  (let ((server (eglot-current-server))
        (names (eglot-trx--extensions-for-modes (list major-mode)))
        (mode major-mode))
    (with-help-window "*eglot-trx status*"
      (princ (format "eglot-trx-mode: %s\nMajor mode: %s\nServer: %s\n\n"
                     (if eglot-trx-mode "on" "off") mode
                     (if server
                         (or (eglot-trx-server-name server)
                             (jsonrpc-name server))
                       "none")))
      (if (null names)
          (princ "No extensions are enabled for this mode.\n")
        (dolist (name names)
          (let* ((ext (eglot-trx--extension name t))
                 (why (cond ((null ext) "unknown extension")
                            ((eglot-trx-active-p name) "active")
                            ((null server) "no server")
                            (t (let ((u (eglot-trx--usable-p ext server)))
                                 (if (eq u t) "inactive" u))))))
            (princ (format "%-28s %s\n%-28s %s\n" name why ""
                           (if ext (eglot-trx-extension-doc ext) "")))))))))

;;;; Keymap

(defvar-keymap eglot-trx-command-map
  :doc "Keymap for eglot-trx commands.
Not bound by default; bind it to a prefix, e.g.
  (keymap-set eglot-mode-map \"C-c e t\" eglot-trx-command-map)"
  "=" #'eglot-trx-expand-region
  "-" #'eglot-trx-contract-region
  "r" #'eglot-trx-rename-file
  "w" #'eglot-trx-workspace-diagnostics
  "d" #'eglot-trx-browse-diagnostic-docs
  "?" #'eglot-trx-status)
(fset 'eglot-trx-command-map eglot-trx-command-map)

(provide 'eglot-trx)

;; The generic extensions.  Loaded after `provide' because they
;; require this file.
(require 'eglot-trx-folding)
(require 'eglot-trx-selection)
(require 'eglot-trx-rename)
(require 'eglot-trx-diagnostics)

;;; eglot-trx.el ends here
