;;; eglot-trx-clangd.el --- eglot-trx extensions for clangd  -*- lexical-binding: t; -*-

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

;; Extensions specific to clangd (https://clangd.llvm.org), the
;; language server of LLVM for C, C++ and Objective-C, using its LSP
;; extensions.  This file is loaded automatically when a `clangd/...'
;; extension is enabled.
;;
;; `clangd/semantic-tokens' teaches Eglot clangd's non-standard
;; semantic token types (concepts, labels, unresolved names) and
;; modifiers (virtual, passed by mutable reference, scopes...).
;;
;; `clangd/inactive-regions' shades code that the preprocessor skips
;; (`#if 0', `#ifdef' branches not taken), as clangd sees it with the
;; file's real compile flags.
;;
;; `clangd/file-status' shows in the mode line what clangd is doing
;; with the file (parsing includes, building the AST...).
;;
;; `clangd/commands' switches between a source file and its header,
;; and describes the symbol at point (qualified name, USR).
;;
;; `clangd/debug' shows clang's AST of the code at point and clangd's
;; memory usage.
;;
;; The commands are in `eglot-trx-clangd-command-map'.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'jsonrpc)
(require 'eglot-trx)

(defgroup eglot-trx-clangd nil
  "Extensions of eglot-trx for clangd."
  :group 'eglot-trx
  :prefix "eglot-trx-clangd-")

(defconst eglot-trx-clangd--server-names '("clangd")
  "The names clangd reports in its serverInfo.")

(defun eglot-trx-clangd--server-p (server)
  "Non-nil if SERVER is clangd.
Before initialization, judge by its command line: an executable named
clangd, or clangd-VERSION as some distributions install it."
  (or (member (eglot-trx-server-name server) eglot-trx-clangd--server-names)
      (when-let* ((proc (ignore-errors (jsonrpc--process server))))
        (cl-some (lambda (arg)
                   (and (stringp arg)
                        (string-match-p "\\`clangd\\(?:-[0-9.]+\\)?\\'"
                                        (file-name-nondirectory arg))))
                 (process-command proc)))))

(defun eglot-trx-clangd--buffer (server uri)
  "Return the buffer of SERVER visiting URI, or nil."
  (eglot--find-buffer-visiting server (eglot-uri-to-path uri)))

;;;; clangd/semantic-tokens

(defface eglot-trx-clangd-concept
  '((t (:inherit font-lock-type-face)))
  "Face for C++20 concepts (clangd semantic tokens)."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-label
  '((t (:inherit font-lock-constant-face)))
  "Face for goto labels (clangd semantic tokens)."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-unknown
  '((t nil))
  "Face for names clangd cannot resolve (semantic tokens).
These are mostly names depending on a template parameter, so the
face is empty by default."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-mutable-argument
  '((t (:underline t)))
  "Face added to arguments passed by non-const reference or pointer.
From clangd semantic tokens: they may be modified by the call."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-virtual
  '((t (:slant italic)))
  "Face added to virtual methods and bases (clangd semantic tokens)."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-deduced
  '((t nil))
  "Face added to types written as `auto' (clangd semantic tokens).
Empty by default."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-dependent-name
  '((t nil))
  "Face added to names depending on a template parameter.
From clangd semantic tokens.  Empty by default."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-constructor-or-destructor
  '((t nil))
  "Face added to the names of constructors and destructors.
From clangd semantic tokens.  Empty by default."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-user-defined
  '((t nil))
  "Face added to user-defined (overloaded) operators.
From clangd semantic tokens.  Empty by default."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-function-scope
  '((t nil))
  "Face added to local variables and parameters (clangd semantic tokens).
Empty by default: customize it to tell locals from other variables."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-class-scope
  '((t nil))
  "Face added to class members (clangd semantic tokens).  Empty by default."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-file-scope
  '((t nil))
  "Face added to symbols local to the file, such as `static' functions.
From clangd semantic tokens.  Empty by default."
  :group 'eglot-trx-clangd)

(defface eglot-trx-clangd-global-scope
  '((t nil))
  "Face added to global symbols (clangd semantic tokens).  Empty by default."
  :group 'eglot-trx-clangd)

(defconst eglot-trx-clangd--token-types
  '(("concept" . eglot-trx-clangd-concept)
    ("label" . eglot-trx-clangd-label)
    ("unknown" . eglot-trx-clangd-unknown))
  "Semantic token types of clangd unknown to Eglot, with their faces.
Not included: `bracket' (the angle brackets of templates and casts),
best left to the major mode.")

(defconst eglot-trx-clangd--token-modifiers
  '(("usedAsMutableReference" . eglot-trx-clangd-mutable-argument)
    ("usedAsMutablePointer" . eglot-trx-clangd-mutable-argument)
    ("virtual" . eglot-trx-clangd-virtual)
    ("deduced" . eglot-trx-clangd-deduced)
    ("dependentName" . eglot-trx-clangd-dependent-name)
    ("constructorOrDestructor" . eglot-trx-clangd-constructor-or-destructor)
    ("userDefined" . eglot-trx-clangd-user-defined)
    ("functionScope" . eglot-trx-clangd-function-scope)
    ("classScope" . eglot-trx-clangd-class-scope)
    ("fileScope" . eglot-trx-clangd-file-scope)
    ("globalScope" . eglot-trx-clangd-global-scope))
  "Semantic token modifiers of clangd unknown to Eglot, with their faces.")

(eglot-trx-define-extension clangd/semantic-tokens
  "Fontify clangd's extra semantic tokens (concepts, virtual, mutable args...)."
  :servers eglot-trx-clangd--server-names
  :capability '(:semanticTokensProvider)
  :setup (lambda ()
           (eglot-trx-add-semtok 'clangd/semantic-tokens
                                 eglot-trx-clangd--token-types
                                 eglot-trx-clangd--token-modifiers))
  :teardown (lambda () (eglot-trx-remove-semtok 'clangd/semantic-tokens))
  :enable #'eglot-trx-semtok-refontify)

;;;; clangd/inactive-regions

(defface eglot-trx-clangd-inactive-code
  '((t (:inherit shadow :extend t)))
  "Face for code the preprocessor skips (clangd inactive regions)."
  :group 'eglot-trx-clangd)

(defvar-local eglot-trx-clangd--inactive-regions nil
  "The last inactive regions clangd sent for this buffer, LSP Ranges.")

(defvar-local eglot-trx-clangd--inactive-overlays nil
  "Overlays showing the inactive regions of this buffer.")

(defun eglot-trx-clangd--remove-inactive ()
  "Remove the inactive region overlays of the current buffer."
  (mapc #'delete-overlay eglot-trx-clangd--inactive-overlays)
  (setq eglot-trx-clangd--inactive-overlays nil))

(defun eglot-trx-clangd--show-inactive ()
  "Show `eglot-trx-clangd--inactive-regions' in the current buffer."
  (eglot-trx-clangd--remove-inactive)
  (when eglot-trx-clangd--inactive-regions
    (save-excursion
      (save-restriction
        (widen)
        (let ((starts (eglot-trx-line-starts)))
          (dolist (range eglot-trx-clangd--inactive-regions)
            (pcase-let* ((`(,beg . ,end) (eglot-trx-range-region starts range))
                         ;; Whole lines, so the shading extends to the
                         ;; window edge like a block.
                         (end (progn
                                (goto-char end)
                                (min (point-max) (1+ (line-end-position)))))
                         (ov (make-overlay beg end nil t nil)))
              (overlay-put ov 'face 'eglot-trx-clangd-inactive-code)
              (overlay-put ov 'eglot-trx-clangd-inactive t)
              (overlay-put ov 'evaporate t)
              (push ov eglot-trx-clangd--inactive-overlays))))))))

(cl-defmethod eglot-handle-notification
  (server (_method (eql textDocument/inactiveRegions))
          &key textDocument regions &allow-other-keys)
  "Record the inactive REGIONS of TEXTDOCUMENT, sent by SERVER, and show them."
  (when-let* ((buffer (eglot-trx-clangd--buffer
                       server (plist-get textDocument :uri))))
    (with-current-buffer buffer
      (let ((version (plist-get textDocument :version)))
        ;; Regions of an older version would be misplaced; clangd sends
        ;; new ones once it has parsed the buffer again.
        (unless (and (numberp version) (/= version eglot--docver))
          (setq eglot-trx-clangd--inactive-regions (append regions nil))
          (when (eglot-trx-active-p 'clangd/inactive-regions)
            (eglot-trx-clangd--show-inactive)))))))

(eglot-trx-define-extension clangd/inactive-regions
  "Shade code the preprocessor skips (#if 0, #ifdef branches not taken)."
  :servers eglot-trx-clangd--server-names
  :capability '(:inactiveRegionsProvider)
  :client-capabilities
  (lambda (server)
    (when (eglot-trx-clangd--server-p server)
      '(:textDocument (:inactiveRegionsCapabilities (:inactiveRegions t)))))
  :enable #'eglot-trx-clangd--show-inactive
  :disable #'eglot-trx-clangd--remove-inactive)

;;;; clangd/file-status

(defvar-local eglot-trx-clangd--file-status nil
  "What clangd last said it is doing with this buffer's file, a string.")

(defun eglot-trx-clangd--status-string (state)
  "Return the mode line string for the file status STATE, or \"\".
STATE is a string such as \"parsing includes, running Hover\"; nothing
is shown when it is idle."
  (if (or (null state) (equal state "idle"))
      ""
    (propertize (concat "clangd:" (car (split-string state ",")))
                'face 'shadow
                'help-echo (concat "clangd: " state))))

(defun eglot-trx-clangd--mode-line ()
  "Return the mode line string showing clangd's file status here."
  (if (eglot-trx-active-p 'clangd/file-status)
      (eglot-trx-clangd--status-string eglot-trx-clangd--file-status)
    ""))

(defvar eglot-trx-clangd-mode-line
  '(:eval (eglot-trx-clangd--mode-line))
  "Mode line construct showing what clangd is doing with the file.
Added to `eglot-mode-line-format' in buffers where the
`clangd/file-status' extension is active.")
(put 'eglot-trx-clangd-mode-line 'risky-local-variable t)

(cl-defmethod eglot-handle-notification
  (server (_method (eql textDocument/clangd.fileStatus))
          &key uri state &allow-other-keys)
  "Record the STATE of the file at URI, sent by SERVER."
  (when-let* ((buffer (eglot-trx-clangd--buffer server uri)))
    (with-current-buffer buffer
      (unless (equal state eglot-trx-clangd--file-status)
        (setq eglot-trx-clangd--file-status state)
        (force-mode-line-update)))))

(defun eglot-trx-clangd--status-enable ()
  "Show clangd's file status in this buffer's mode line."
  (unless (memq 'eglot-trx-clangd-mode-line eglot-mode-line-format)
    (setq-local eglot-mode-line-format
                (append eglot-mode-line-format
                        '(eglot-trx-clangd-mode-line)))))

(defun eglot-trx-clangd--status-disable ()
  "Undo `eglot-trx-clangd--status-enable'."
  (when (local-variable-p 'eglot-mode-line-format)
    (setq-local eglot-mode-line-format
                (remq 'eglot-trx-clangd-mode-line eglot-mode-line-format)))
  (setq eglot-trx-clangd--file-status nil))

(eglot-trx-define-extension clangd/file-status
  "Show in the mode line what clangd is doing with the file."
  :servers eglot-trx-clangd--server-names
  :init-options
  (lambda (server)
    (when (eglot-trx-clangd--server-p server)
      '(:clangdFileStatus t)))
  :enable #'eglot-trx-clangd--status-enable
  :disable #'eglot-trx-clangd--status-disable)

;;;; clangd/commands

(defun eglot-trx-clangd--request (method params)
  "Send request METHOD with PARAMS to the current server; return the result."
  (eglot--request (eglot--current-server-or-lose) method params))

(defun eglot-trx-clangd-switch-source-header (&optional other-window)
  "Visit the header of the current source file, or the source of the header.
clangd finds it from the project's index, not only by file name.
With prefix argument OTHER-WINDOW, visit it in another window."
  (interactive "P")
  (eglot-trx-require-active 'clangd/commands)
  (let ((uri (eglot-trx-clangd--request
              :textDocument/switchSourceHeader
              (eglot--TextDocumentIdentifier))))
    (unless (stringp uri)
      (user-error "No corresponding header or source file found"))
    (funcall (if other-window #'find-file-other-window #'find-file)
             (eglot-uri-to-path uri))))

(defun eglot-trx-clangd-qualified-name (info)
  "Return the qualified name of the symbol of INFO, a SymbolDetails plist.
clangd gives the container with a trailing \"::\", such as
\"std::vector::\" for push_back."
  (let ((container (plist-get info :containerName))
        (name (plist-get info :name)))
    (when (stringp name)
      (if (and (stringp container) (not (string-empty-p container)))
          (concat (string-remove-suffix "::" container) "::" name)
        name))))

(defun eglot-trx-clangd--symbol-info ()
  "Return clangd's SymbolDetails for the symbol at point, as a list."
  (append (eglot-trx-clangd--request :textDocument/symbolInfo
                                     (eglot--TextDocumentPositionParams))
          nil))

(defun eglot-trx-clangd-symbol-info (&optional copy)
  "Show the qualified name and USR of the symbol at point.
The USR (Unified Symbol Resolution) identifies the symbol across
translation units, as clang's tools and indexes know it.  With prefix
argument COPY, also copy the qualified name to the kill ring."
  (interactive "P")
  (eglot-trx-require-active 'clangd/commands)
  (let ((infos (or (eglot-trx-clangd--symbol-info)
                   (user-error "No symbol at point"))))
    (when copy
      (kill-new (eglot-trx-clangd-qualified-name (car infos))))
    (message "%s"
             (mapconcat (lambda (info)
                          (format "%s  %s"
                                  (eglot-trx-clangd-qualified-name info)
                                  (propertize (or (plist-get info :usr) "")
                                              'face 'shadow)))
                        infos "\n"))))

(eglot-trx-define-extension clangd/commands
  "Switch between source and header, describe the symbol at point."
  :servers eglot-trx-clangd--server-names)

;;;; clangd/debug

(define-button-type 'eglot-trx-clangd-ast
  'action #'eglot-trx-clangd--ast-visit
  'follow-link t
  'face nil
  'help-echo "mouse-2, RET: show in source")

(defun eglot-trx-clangd--ast-visit (button)
  "Show the source of the AST node at BUTTON."
  (let ((buf (button-get button 'source))
        (beg (button-get button 'beg))
        (end (button-get button 'end)))
    (unless (buffer-live-p buf) (user-error "Source buffer is gone"))
    (pop-to-buffer buf)
    (goto-char beg)
    (push-mark end nil t)))

(defun eglot-trx-clangd--insert-ast (node source depth &optional starts)
  "Insert the AST NODE at DEPTH, a plist from textDocument/ast.
SOURCE is the buffer the node is about.  Each node is a button
selecting its source.  STARTS is the `eglot-trx-line-starts' of
SOURCE, found if nil."
  (let* ((range (plist-get node :range))
         (starts (or starts
                     (with-current-buffer source
                       (save-restriction
                         (widen)
                         (eglot-trx-line-starts)))))
         (region (and range
                      (with-current-buffer source
                        (save-excursion
                          (save-restriction
                            (widen)
                            (eglot-trx-range-region starts range)))))))
    (insert (make-string (* 2 depth) ?\s))
    (let ((label (plist-get node :kind)))
      (if region
          (insert-text-button label 'type 'eglot-trx-clangd-ast
                              'source source
                              'beg (car region) 'end (cdr region))
        (insert label)))
    (when-let* ((detail (plist-get node :detail)))
      (insert " " (propertize detail 'face 'font-lock-variable-name-face)))
    (insert " " (propertize (format "(%s)" (plist-get node :role))
                            'face 'shadow)
            "\n")
    (cl-loop for child across (or (plist-get node :children) [])
             do (eglot-trx-clangd--insert-ast child source (1+ depth) starts))))

(defun eglot-trx-clangd-view-ast (&optional dump)
  "Show clang's AST for the region, or the innermost node at point.
Each node is a button selecting its source.  With prefix argument
DUMP, show clang's own dump of the node (as `clang -Xclang
-ast-dump' prints it) instead."
  (interactive "P")
  (eglot-trx-require-active 'clangd/debug)
  (let* ((source (current-buffer))
         (range (if (use-region-p)
                    (eglot-region-range (region-beginning) (region-end))
                  (eglot-region-range (point) (point))))
         (node (or (eglot-trx-clangd--request
                    :textDocument/ast
                    `(:textDocument ,(eglot--TextDocumentIdentifier)
                      :range ,range))
                   (user-error "No AST node here")))
         (buf (get-buffer-create "*clangd AST*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (special-mode)
        (if dump
            (insert (or (plist-get node :arcana) ""))
          (eglot-trx-clangd--insert-ast node source 0))
        (goto-char (point-min))))
    (display-buffer buf)))

(defcustom eglot-trx-clangd-memory-threshold (* 1024 1024)
  "Entries of clangd's memory usage smaller than this many bytes are grouped.
`eglot-trx-clangd-memory-usage' shows them as one line per parent."
  :type 'natnum
  :group 'eglot-trx-clangd)

(defun eglot-trx-clangd--memory-name (key)
  "Return the name to show for the memory usage KEY, a keyword."
  (let ((name (substring (symbol-name key) 1)))
    (if (string-prefix-p "file://" name)
        (abbreviate-file-name (eglot-uri-to-path name))
      name)))

(defun eglot-trx-clangd--insert-memory (name tree depth)
  "Insert the memory usage TREE, called NAME, at DEPTH.
TREE is a plist from $/memoryUsage: :_total and :_self in bytes, and
the children by name."
  (let ((children (cl-loop for (k v) on tree by #'cddr
                           unless (memq k '(:_total :_self))
                           collect (cons k v)))
        (small 0) (small-count 0))
    (insert (format "%9s  %s%s\n"
                    (file-size-human-readable (plist-get tree :_total))
                    (make-string (* 2 depth) ?\s) name))
    (dolist (child (sort children :key (lambda (c) (plist-get (cdr c) :_total))
                         :reverse t))
      (let ((total (plist-get (cdr child) :_total)))
        (if (< total eglot-trx-clangd-memory-threshold)
            (progn (cl-incf small total) (cl-incf small-count))
          (eglot-trx-clangd--insert-memory
           (eglot-trx-clangd--memory-name (car child)) (cdr child)
           (1+ depth)))))
    (when (cl-plusp small-count)
      (insert (propertize
               (format "%9s  %s%d smaller %s\n"
                       (file-size-human-readable small)
                       (make-string (* 2 (1+ depth)) ?\s) small-count
                       (if (= small-count 1) "entry" "entries"))
               'face 'shadow)))))

(defun eglot-trx-clangd-memory-usage ()
  "Show how much memory clangd uses, and for what.
Entries smaller than `eglot-trx-clangd-memory-threshold' are grouped."
  (interactive)
  (eglot-trx-require-active 'clangd/debug)
  (let ((tree (eglot-trx-clangd--request :$/memoryUsage nil))
        (buf (get-buffer-create "*clangd memory usage*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (special-mode)
        (eglot-trx-clangd--insert-memory "clangd" tree 0)
        (goto-char (point-min))))
    (display-buffer buf)))

(eglot-trx-define-extension clangd/debug
  "View clang's AST at point and clangd's memory usage."
  :servers eglot-trx-clangd--server-names
  :capability '(:astProvider))

;;;; Keymap

(defvar-keymap eglot-trx-clangd-command-map
  :doc "Keymap for eglot-trx's clangd commands.
Not bound by default; e.g.
  (keymap-set eglot-trx-command-map \"C\" \\='eglot-trx-clangd-command-map)"
  "o" #'eglot-trx-clangd-switch-source-header
  "i" #'eglot-trx-clangd-symbol-info
  "a" #'eglot-trx-clangd-view-ast
  "m" #'eglot-trx-clangd-memory-usage)
(fset 'eglot-trx-clangd-command-map eglot-trx-clangd-command-map)

(provide 'eglot-trx-clangd)
;;; eglot-trx-clangd.el ends here
