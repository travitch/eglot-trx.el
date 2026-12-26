;;; eglot-trx.el --- Unobtrusive extensions for Eglot  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tristan Ravitch

;; Author: Tristan Ravitch
;; Version: 0.1.0
;; Package-Requires: ((emacs "31.1") (eglot "1.24") (quicksand "0.1.0"))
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
;; workspace diagnostics, diagnostic documentation links, code
;; lenses, ...), a documentation viewer (`docview'), plus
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
;; language server (`ty/semantic-tokens', `rust-analyzer/runnables')
;; and live in a separate file per server (eglot-trx-ty.el,
;; eglot-trx-rust-analyzer.el) that is loaded on demand.
;;
;; An extension enabled for a mode is only activated in a buffer when
;; the buffer's server advertises the capability the extension needs
;; (respecting `eglot-ignored-server-capabilities') and, for
;; server-specific extensions, when the server is recognized (by its
;; serverInfo name or otherwise).  Use
;; \\[eglot-trx-status] to see what is active in the current buffer.
;;
;; New extensions are declared with `eglot-trx-define-extension'.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'jsonrpc)
(require 'project)
(require 'xref)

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
works with.  If neither this nor SERVER-P is set, any server.")
  (server-p nil :documentation
            "Function of one argument, an initialized server, returning
non-nil if the extension works with it.  For servers that send no
serverInfo.  The extension works with a server matching either this
or SERVERS.")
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
nil.  Merged recursively; values the user configured take precedence.")
  (client-capabilities nil :documentation
                       "Function of one argument, a server about to be
initialized, returning a plist of client capabilities to advertise in
addition to Eglot's, or nil.  Merged recursively into Eglot's.")
  (workspace-configuration nil :documentation
                           "Function of one argument, a server the
extension is usable with, returning a plist of workspace configuration
settings, or nil.  Merged recursively into the configuration Eglot
sends; values from `eglot-workspace-configuration' take precedence."))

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
               the extension supports.
  :server-p    function of an initialized server returning non-nil if
               the extension supports it, for servers that send no
               serverInfo; typically it calls
               `eglot-trx-server-command-p'.  An extension with
               :servers, :server-p or both supports a server that
               either matches; with neither, it supports any server.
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
               Nested plists are merged recursively with the user's
               options and other extensions'; where both set the same
               value, the user's (then the earlier extension's) wins.
  :client-capabilities
               function of a server returning a plist of client
               capabilities to advertise in addition to Eglot's, or
               nil.  Called like :init-options functions; the plist
               is merged recursively into Eglot's capabilities.
  :workspace-configuration
               function of a server returning a plist of workspace
               settings (in the format of
               `eglot-workspace-configuration'), or nil.  Called only
               for initialized servers the extension is enabled and
               usable for.  The plist is merged recursively into what
               Eglot sends with workspace/didChangeConfiguration and
               uses to answer workspace/configuration; where both set
               the same value, the user's `eglot-workspace-configuration'
               (then the earlier extension's) wins.

To answer workspace/configuration requests with computed values, see
`eglot-trx-add-configuration-handler'."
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
        (server-p (eglot-trx-extension-server-p ext))
        (cap (eglot-trx-extension-capability ext)))
    (cond ((and (or servers server-p)
                (not (member (eglot-trx-server-name server) servers))
                (not (and server-p
                          (condition-case err (funcall server-p server)
                            (error
                             (display-warning
                              'eglot-trx
                              (format "Extension `%s' failed in :server-p: %s"
                                      (eglot-trx-extension-name ext)
                                      (error-message-string err)))
                             nil)))))
           (let ((have (or (eglot-trx-server-name server) "unnamed server")))
             (if servers
                 (format "needs server %s%s, have %s"
                         (string-join servers " or ")
                         (if server-p " (or one recognized by :server-p)" "")
                         have)
               (format "server not supported (not recognized by \
:server-p), have %s" have))))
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

(defun eglot-trx-show-locations (response what)
  "Go to the Location or LocationLinks in RESPONSE, a request result.
RESPONSE may be a single location, a vector or a list of them.  With
several, let the user choose.  WHAT describes them in messages."
  (let* ((locs (cond ((vectorp response) (append response nil))
                     ((and (consp response) (keywordp (car response)))
                      (list response))
                     (t response)))
         (xrefs (eglot--collecting-xrefs (collect)
                  (dolist (loc locs)
                    (collect (eglot--xref-make-match
                              what
                              (or (plist-get loc :targetUri)
                                  (plist-get loc :uri))
                              (or (plist-get loc :targetSelectionRange)
                                  (plist-get loc :range))))))))
    (unless xrefs (user-error "No %s found" what))
    (xref-push-marker-stack)
    (funcall xref-show-definitions-function (lambda () xrefs)
             `((window . ,(selected-window))
               (display-action)))))

(defun eglot-trx-line-starts ()
  "Return a vector of the beginnings of the lines of the buffer.
The buffer must be widened.  For `eglot-trx-line-position' and
`eglot-trx-range-region'."
  (save-excursion
    (goto-char (point-min))
    (let ((starts (list (point))))
      (while (and (zerop (forward-line 1)) (not (eobp)))
        (push (point) starts))
      (vconcat (nreverse starts)))))

(defun eglot-trx-line-position (starts line character)
  "Return the position of LINE and CHARACTER, in LSP units.
STARTS is from `eglot-trx-line-starts'.  The buffer must be widened.
This may move point."
  (if (>= line (length starts))
      (point-max)
    (goto-char (aref starts line))
    (funcall eglot-move-to-linepos-function
             (if (wholenump character) character 0))
    (point)))

(defun eglot-trx-range-region (starts range)
  "Return the region (BEG . END) of the LSP RANGE.
STARTS is from `eglot-trx-line-starts'.  The buffer must be widened.
This may move point.

`eglot-range-region' does the same for one range, but counts lines
from the beginning of the buffer each time: use this for many."
  (cl-flet ((point-of (position)
              (eglot-trx-line-position starts (plist-get position :line)
                                       (plist-get position :character))))
    (cons (point-of (plist-get range :start))
          (point-of (plist-get range :end)))))

(defun eglot-trx-server-command (server)
  "Return the command line of SERVER, a list of strings, or nil.
If it runs in a sandbox (see `eglot-trx-sandbox-mode'), this is the
server's own command, not that of the sandbox."
  (when-let* ((proc (ignore-errors (jsonrpc--process server)))
              (command (process-command proc))
              ((consp command)))
    (or (cdr (eglot-trx--command-sandbox command)) command)))

(defun eglot-trx--command-sandbox (command)
  "Return the sandbox that COMMAND, a list, starts, or nil.
The value is (PROFILE . SANDBOXED-COMMAND)."
  (and (stringp (car command))
       (not (string-empty-p (car command)))
       (get-text-property 0 'eglot-trx-sandbox (car command))))

(defun eglot-trx-server-command-p (server program &rest args)
  "Non-nil if SERVER's command line runs the executable PROGRAM.
Useful before initialization, when the server's name is not yet
known.  Matches PROGRAM anywhere in the command, so wrappers such as
\"uvx ty server\" are recognized.  If ARGS are given, each must also
appear in the command line, verbatim, after PROGRAM: for programs
that are only a language server with some option, such as \"tsc
--lsp\"."
  (when-let* ((tail (cl-loop for rest on (eglot-trx-server-command server)
                             for arg = (car rest)
                             when (and (stringp arg)
                                       (equal (file-name-nondirectory arg)
                                              program))
                             return rest)))
    (cl-every (lambda (arg) (member arg (cdr tail))) args)))

(defun eglot-trx-update-server-mode-lines (server)
  "Update the mode line of each buffer that SERVER manages.
For status shown in `eglot-mode-line-format', which only appears in
SERVER's buffers.  Cheaper than `force-mode-line-update' with an
argument, which redraws the mode line of every window."
  (dolist (buffer (eglot--managed-buffers server))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (force-mode-line-update)))))

;;;; Initialization options and client capabilities

(defun eglot-trx--merge-init-options (base extra)
  "Merge plist EXTRA into the initializationOptions BASE, recursively.
Where both have a plist for a key, the plists are merged; otherwise
BASE's value is kept, so values already present win.  This lets
several extensions, and the user, each contribute keys to the same
nested object (e.g. jdtls's extendedClientCapabilities).  BASE may be
a plist or Eglot's empty JSON object, at any level; an empty JSON
object is replaced by EXTRA, and a non-empty hash table is kept
unchanged."
  (cl-flet ((plistp (x) (and (consp x) (keywordp (car x)))))
    (cond ((null extra) base)
          ((null base) extra)
          ((and (hash-table-p base) (zerop (hash-table-count base))) extra)
          ((and (plistp base) (plistp extra))
           (let ((result (copy-sequence base)))
             (cl-loop for (k v) on extra by #'cddr
                      for probe = (plist-member result k)
                      ;; A value explicitly present in BASE, even nil
                      ;; or :json-false, is kept unless both are
                      ;; objects to merge.
                      do (setq result
                               (plist-put result k
                                          (if probe
                                              (let ((old (cadr probe)))
                                                (if (or (plistp old)
                                                        (hash-table-p old))
                                                    (eglot-trx--merge-init-options
                                                     old v)
                                                  old))
                                            v))))
             result))
          (t base))))

(defun eglot-trx--merge-capabilities (base extra)
  "Merge the capabilities plist EXTRA into BASE, recursively.
Where both have a plist for a key, the plists are merged; otherwise
EXTRA's value wins.  An empty JSON object in BASE is replaced, and a
non-empty hash table is kept."
  (cl-flet ((plistp (x) (and (consp x) (keywordp (car x)))))
    (cond ((null extra) base)
          ((and (hash-table-p base) (zerop (hash-table-count base))) extra)
          ((hash-table-p base) base)
          ((and (plistp base) (plistp extra))
           (let ((result (copy-sequence base)))
             (cl-loop for (k v) on extra by #'cddr
                      do (setq result
                               (plist-put result k
                                          (if (plist-member result k)
                                              (eglot-trx--merge-capabilities
                                               (plist-get result k) v)
                                            v))))
             result))
          (t extra))))

(defun eglot-trx--collect-from-extensions (server slot what merge init
                                                  &optional usable-only)
  "Fold the results of SLOT functions of SERVER's extensions into INIT.
SLOT is an accessor of `eglot-trx-extension'; its function is called
with SERVER and the result combined with MERGE.  WHAT names the
result in warnings.  If USABLE-ONLY, skip extensions that are not
usable with SERVER (see `eglot-trx--usable-p'), which needs SERVER
to be initialized."
  (let ((acc init))
    (when (bound-and-true-p eglot-trx-mode)
      (dolist (name (eglot-trx--extensions-for-modes
                     (eglot--major-modes server)))
        (when-let* ((ext (eglot-trx--extension name t))
                    (fn (funcall slot ext))
                    ((or (not usable-only)
                         (eq t (eglot-trx--usable-p ext server)))))
          (condition-case err
              (setq acc (funcall merge acc (funcall fn server)))
            (error (display-warning
                    'eglot-trx
                    (format "Extension `%s' failed computing %s: %s"
                            name what (error-message-string err))))))))
    acc))

(cl-defmethod eglot-initialization-options :around (server)
  "Add initializationOptions from eglot-trx extensions enabled for SERVER."
  (eglot-trx--collect-from-extensions
   server #'eglot-trx-extension-init-options "init options"
   #'eglot-trx--merge-init-options (cl-call-next-method)))

(cl-defmethod eglot-client-capabilities :around (server)
  "Add client capabilities from eglot-trx extensions enabled for SERVER."
  (eglot-trx--collect-from-extensions
   server #'eglot-trx-extension-client-capabilities "client capabilities"
   #'eglot-trx--merge-capabilities (cl-call-next-method)))

;;;; Workspace configuration

;; Eglot has no generic function for the workspace configuration, so
;; extensions' :workspace-configuration is added by advising
;; `eglot--workspace-configuration-plist', the one function computing
;; it for workspace/didChangeConfiguration, for answering
;; workspace/configuration and for `eglot-show-workspace-configuration'.
;; Alternatives miss some of these (methods of `eglot-handle-request'),
;; or are overridden by the user's own setting (a function as the
;; default value of `eglot-workspace-configuration').  The advice is
;; added and removed by `eglot-trx-mode'.

(defun eglot-trx--workspace-configuration-advice (orig server &optional path)
  "Around advice for `eglot--workspace-configuration-plist'.
Call ORIG with SERVER and PATH, then merge into the result the plists
of the :workspace-configuration functions of the extensions usable
with SERVER.  The user's values win."
  (eglot-trx--collect-from-extensions
   server #'eglot-trx-extension-workspace-configuration
   "workspace configuration" #'eglot-trx--merge-init-options
   (funcall orig server path) t))

(defvar eglot-trx--configuration-handlers nil
  "Alist of (NAME . FUNCTION) registered by `eglot-trx-add-configuration-handler'.")

(defun eglot-trx-add-configuration-handler (name function)
  "Let FUNCTION answer workspace/configuration requests for extension NAME.
When a server asks for a configuration section (ConfigurationItem)
that the workspace configuration does not set, FUNCTION is called
with three arguments: the server, the section (a string such as
\"java.format.tabSize\", or nil) and the file name of the item's
scopeUri (or nil).  It returns the value to send, or nil if it has
none; use :json-false for false.

The workspace configuration is the user's
`eglot-workspace-configuration' plus extensions'
:workspace-configuration, so values set there always win.  Dotted
sections are looked up in it as nested objects: \"a.b\" finds the
value of :b in the value of :a.

FUNCTION is only consulted for servers NAME is enabled and usable
for (see `eglot-trx-enabled-for-server-p'), so it may be registered
when the extension's file is loaded.  Handlers are tried in the
order registered, until one returns non-nil.  Registering again for
NAME replaces its function."
  (if-let* ((entry (assq name eglot-trx--configuration-handlers)))
      (setcdr entry function)
    (setq eglot-trx--configuration-handlers
          (append eglot-trx--configuration-handlers
                  (list (cons name function))))))

(defun eglot-trx-remove-configuration-handler (name)
  "Undo `eglot-trx-add-configuration-handler' for extension NAME."
  (setq eglot-trx--configuration-handlers
        (assq-delete-all name eglot-trx--configuration-handlers)))

(defun eglot-trx--configuration-lookup (config parts)
  "Return the value of the section PARTS in the plist CONFIG, or nil.
PARTS is a dotted section split at the dots.  Keys may themselves
contain dots: (\"a\" \"b\" \"c\") matches (:a (:b (:c VALUE))) and
\(:a.b (:c VALUE)), longest key first."
  (when (and (consp config) (keywordp (car config)))
    (cl-loop for n from (length parts) downto 1
             for probe = (plist-member
                          config
                          (intern (concat ":" (string-join
                                               (take n parts) "."))))
             thereis (and probe
                          (if (= n (length parts))
                              (cadr probe)
                            (eglot-trx--configuration-lookup
                             (cadr probe) (nthcdr n parts)))))))

(defun eglot-trx--configuration-value (server section path config)
  "Return the value of configuration SECTION for SERVER, or nil.
PATH is the file name of the scope, or nil.  Look the dotted SECTION
up in CONFIG, a function of PATH returning the workspace
configuration, then ask the handlers of
`eglot-trx-add-configuration-handler'."
  (or (and section (string-search "." section)
           (eglot-trx--configuration-lookup (funcall config path)
                                            (split-string section "\\.")))
      (cl-loop for (name . fn) in eglot-trx--configuration-handlers
               thereis
               (and (eglot-trx-enabled-for-server-p name server)
                    (condition-case err
                        (funcall fn server section path)
                      (error
                       (display-warning
                        'eglot-trx
                        (format "Extension `%s' failed answering \
configuration %s: %s"
                                name section (error-message-string err)))
                       nil))))))

(cl-defmethod eglot-handle-request :around
  (server (_method (eql workspace/configuration)) &key items)
  "Answer the configuration ITEMS of SERVER that Eglot cannot.
Eglot only matches sections with top-level keys of the workspace
configuration.  Look dotted sections up as nested objects, then ask
the handlers of `eglot-trx-add-configuration-handler'."
  (let ((result (cl-call-next-method)))
    (when (and (bound-and-true-p eglot-trx-mode) (vectorp result))
      (let* ((cache nil)
             (config
              (lambda (path)
                (let ((hit (assoc path cache)))
                  (unless hit
                    (setq hit (cons path (eglot--workspace-configuration-plist
                                          server path)))
                    (push hit cache))
                  (cdr hit)))))
        (cl-loop for item in (append items nil)
                 for i from 0 below (length result)
                 unless (aref result i)
                 do (aset result i
                          (let ((scope (plist-get item :scopeUri)))
                            (eglot-trx--configuration-value
                             server (plist-get item :section)
                             (and scope (eglot-uri-to-path scope))
                             config))))))
    result))

;;;; Formatting options

(defcustom eglot-trx-indent-offset-variables
  '((java-ts-mode . java-ts-mode-indent-offset)
    (c-ts-base-mode . c-ts-mode-indent-offset)
    (csharp-ts-mode . csharp-ts-mode-indent-offset)
    (typescript-ts-base-mode . typescript-ts-mode-indent-offset)
    (typescript-mode . typescript-indent-level)
    (json-ts-mode . json-ts-mode-indent-offset)
    (js-base-mode . js-indent-level)
    (css-base-mode . css-indent-offset)
    (python-base-mode . python-indent-offset)
    (rust-ts-mode . rust-ts-mode-indent-offset)
    (rust-mode . rust-indent-offset)
    (go-ts-mode . go-ts-mode-indent-offset)
    (lua-ts-mode . lua-ts-indent-offset)
    (ruby-base-mode . ruby-indent-level)
    (sh-base-mode . sh-basic-offset)
    (cmake-ts-mode . cmake-ts-mode-indent-offset)
    (elixir-ts-mode . elixir-ts-indent-offset))
  "Variables holding the indentation step of major modes.
An alist of entries (MODE . VARIABLE), tried in order by
`eglot-trx-indent-offset': the first entry whose MODE the buffer's
major mode is or derives from, and whose VARIABLE is bound to an
integer, gives the step."
  :type '(alist :key-type (symbol :tag "Major mode")
                :value-type (variable :tag "Variable")))

(defvar c-basic-offset)
(defvar c-buffer-is-cc-mode)

(defun eglot-trx-indent-offset (&optional buffer)
  "Return the indentation step of BUFFER, or the current buffer.
Use the major mode's variable in `eglot-trx-indent-offset-variables',
then `c-basic-offset' in CC Mode buffers, else `tab-width'."
  (with-current-buffer (or buffer (current-buffer))
    (or (cl-loop for (mode . var) in eglot-trx-indent-offset-variables
                 when (and (derived-mode-p mode)
                           (boundp var)
                           (integerp (symbol-value var)))
                 return (symbol-value var))
        (and (bound-and-true-p c-buffer-is-cc-mode)
             (boundp 'c-basic-offset)
             (integerp c-basic-offset)
             c-basic-offset)
        tab-width)))

(defun eglot-trx-formatting-options (&optional buffer)
  "Return LSP FormattingOptions for BUFFER, or the current buffer.
A plist (:tabSize N :insertSpaces BOOL).  N is the indentation step
\(`eglot-trx-indent-offset'), which is how servers generating code
use it, and BOOL is t or :json-false following `indent-tabs-mode'."
  (with-current-buffer (or buffer (current-buffer))
    `(:tabSize ,(eglot-trx-indent-offset)
      :insertSpaces ,(if indent-tabs-mode :json-false t))))

;;;; Client-side commands

(defvar eglot-trx--client-commands nil
  "Alist of (COMMAND . FUNCTION) registered by `eglot-trx-add-client-command'.")

(defun eglot-trx-add-client-command (command function)
  "Run FUNCTION when Eglot is asked to execute the LSP command COMMAND.
COMMAND is a string.  Some servers expect the client to implement
commands they put in code lenses, code actions and so on (e.g.
\"rust-analyzer.runSingle\"), rather than having
workspace/executeCommand sent back to them.  FUNCTION is called with
the server and the command's arguments, as a list."
  (setf (alist-get command eglot-trx--client-commands nil nil #'equal)
        function))

(defun eglot-trx-remove-client-command (command)
  "Undo `eglot-trx-add-client-command' for COMMAND."
  (setf (alist-get command eglot-trx--client-commands nil t #'equal) nil))

(cl-defmethod eglot-execute :around (server action)
  "Run ACTION with a client-side handler for SERVER, if it has one.
See `eglot-trx-add-client-command'."
  (if-let* ((command (plist-get action :command))
            ((stringp command))
            (fn (alist-get command eglot-trx--client-commands
                           nil nil #'equal)))
      (funcall fn server (append (plist-get action :arguments) nil))
    (cl-call-next-method)))

;;;; Semantic tokens

(defvar eglot-trx--semtok-names nil
  "Semantic token names added to Eglot's lists by `eglot-trx-add-semtok'.
An alist mapping (VARIABLE . NAME) to the list of owners using it.")

(defun eglot-trx-add-semtok (owner types modifiers)
  "Teach Eglot semantic token TYPES and MODIFIERS, on behalf of OWNER.
TYPES and MODIFIERS are alists (NAME . FACE).  Each NAME is added to
`eglot-semantic-token-types' or `eglot-semantic-token-modifiers', and
Eglot's face for it, `eglot-semantic-NAME', is made an alias of FACE.
An existing face of that name is left alone: Eglot's own, or one set
up by another owner.  OWNER is a symbol, used by
`eglot-trx-remove-semtok'."
  (pcase-dolist (`(,var . ,vals) `((eglot-semantic-token-types . ,types)
                                   (eglot-semantic-token-modifiers
                                    . ,modifiers)))
    (pcase-dolist (`(,name . ,face) vals)
      (let ((sym (intern (concat "eglot-semantic-" name)))
            (key (cons var name)))
        (unless (or (get sym 'face-alias) (get sym 'face-defface-spec))
          (put sym 'face-alias face))
        (unless (or (assoc key eglot-trx--semtok-names)
                    (member name (symbol-value var)))
          ;; Only names we add are tracked, and later removed.
          (set var (append (symbol-value var) (list name)))
          (push (list key) eglot-trx--semtok-names))
        (when-let* ((entry (assoc key eglot-trx--semtok-names)))
          (cl-pushnew owner (cdr entry)))))))

(defun eglot-trx-remove-semtok (owner)
  "Undo `eglot-trx-add-semtok' for OWNER.
Names no other owner uses are removed from Eglot's lists."
  (dolist (entry eglot-trx--semtok-names)
    (setcdr entry (delq owner (cdr entry)))
    (unless (cdr entry)
      (pcase-let ((`(,var . ,name) (car entry)))
        (set var (remove name (symbol-value var))))))
  (setq eglot-trx--semtok-names (cl-remove-if-not #'cdr
                                                  eglot-trx--semtok-names)))

(defun eglot-trx-semtok-refontify ()
  "Refontify the current buffer with semantic tokens.
Token decodings Eglot cached before the token lists changed are
discarded."
  (when-let* ((server (eglot-current-server)))
    (clrhash (slot-value server 'semtok-cache)))
  (when (bound-and-true-p eglot-semantic-tokens-mode)
    (font-lock-flush)))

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
        (advice-add 'eglot--workspace-configuration-plist :around
                    #'eglot-trx--workspace-configuration-advice)
        (pcase-dolist (`(,_ . ,exts) eglot-trx-extensions)
          (dolist (name exts)
            (when-let* ((ext (eglot-trx--extension name t)))
              (eglot-trx--ensure-setup ext))))
        (eglot-trx--refresh-all))
    (remove-hook 'eglot-managed-mode-hook #'eglot-trx--managed-mode-hook)
    (advice-remove 'eglot--workspace-configuration-plist
                   #'eglot-trx--workspace-configuration-advice)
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
      (when-let* ((process (and server
                                (ignore-errors (jsonrpc--process server))))
                  (command (process-command process))
                  ((consp command)))
        (princ (format "Sandbox: %s\n\n"
                       (or (car (eglot-trx--command-sandbox command)) "none"))))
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
  "l" #'eglot-trx-code-lens-execute
  "v" #'eglot-trx-docview-toggle
  "V" #'eglot-trx-docview-pin
  "?" #'eglot-trx-status)
(fset 'eglot-trx-command-map eglot-trx-command-map)

(provide 'eglot-trx)

;; The generic extensions.  Loaded after `provide' because they
;; require this file.
(require 'eglot-trx-folding)
(require 'eglot-trx-selection)
(require 'eglot-trx-rename)
(require 'eglot-trx-diagnostics)
(require 'eglot-trx-code-lens)
(require 'eglot-trx-docview)
(require 'eglot-trx-ignores-eglot)

;;; eglot-trx.el ends here
