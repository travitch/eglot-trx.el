;;; eglot-trx-docview-devdocs.el --- DevDocs source for the documentation view  -*- lexical-binding: t; -*-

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

;; The `devdocs' source of the documentation view looks the symbol at
;; point up in the documents installed by the devdocs package
;; (`devdocs-install'), offline.  The documents are read directly from
;; `devdocs-data-dir', so the package is only needed to install them.
;;
;; The documents searched are those of `devdocs-current-docs' if it is
;; set in the buffer, else the installed documents matching
;; `eglot-trx-docview-devdocs-alist' for the major mode.  The subject's
;; :names are tried in order; a qualified name (\"os.path.join\",
;; \"HashMap::new\") matches entries ending with it, an unqualified one
;; only an entry that is the sole one ending with it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'dom)
(require 'eglot-trx)
(require 'eglot-trx-docview)

(defvar devdocs-data-dir)
(defvar devdocs-current-docs)

(defcustom eglot-trx-docview-devdocs-alist
  '(((rust-mode rust-ts-mode) "\\`rust\\'")
    ((python-mode python-ts-mode) "\\`python~")
    ((c-mode c-ts-mode) "\\`c\\'")
    ((c++-mode c++-ts-mode) "\\`cpp\\'")
    ((js-mode js-ts-mode typescript-ts-base-mode)
     "\\`javascript\\'" "\\`dom\\'" "\\`node\\(?:~\\|\\'\\)")
    ((go-mode go-ts-mode) "\\`go\\'")
    ((java-mode java-ts-mode) "\\`openjdk~")
    ((emacs-lisp-mode) "\\`elisp\\'"))
  "Which installed DevDocs documents to search, per major mode.
Each element is (MODES REGEXP...): the documents whose slug (such as
\"python~3.14\") matches a REGEXP are searched in buffers of MODES, a
mode or list of modes (derived modes match).  A buffer-local
`devdocs-current-docs' takes precedence."
  :type '(alist :key-type (choice (symbol :tag "Major mode")
                                  (repeat :tag "Major modes" symbol))
                :value-type (repeat regexp))
  :group 'eglot-trx-docview)

(defun eglot-trx-docview-devdocs--dir ()
  "Return the directory of the installed DevDocs documents."
  (if (boundp 'devdocs-data-dir)
      devdocs-data-dir
    (locate-user-emacs-file "devdocs")))

(defvar eglot-trx-docview-devdocs--cache (make-hash-table :test #'equal)
  "Parsed files: FILE to (MTIME . VALUE).")

(defun eglot-trx-docview-devdocs--cached (file parse)
  "Return the result of PARSE on FILE's contents, cached by mtime.
PARSE is called in a buffer holding the contents."
  (let ((mtime (file-attribute-modification-time (file-attributes file)))
        (cached (gethash file eglot-trx-docview-devdocs--cache)))
    (if (and cached (equal (car cached) mtime))
        (cdr cached)
      (let ((value (with-temp-buffer
                     (insert-file-contents file)
                     (funcall parse))))
        (puthash file (cons mtime value) eglot-trx-docview-devdocs--cache)
        value))))

(defun eglot-trx-docview-devdocs--installed ()
  "Return the metadata alists of the installed documents."
  (let ((dir (eglot-trx-docview-devdocs--dir)))
    (when (file-directory-p dir)
      (cl-loop for name in (directory-files dir nil "\\`[^.]")
               for file = (expand-file-name (concat name "/metadata") dir)
               for meta = (and (file-readable-p file)
                               (ignore-errors
                                 (eglot-trx-docview-devdocs--cached
                                  file (lambda () (read (current-buffer))))))
               ;; Format version 1: (1 . ALIST).
               when (eql (car-safe meta) 1)
               collect (cdr meta)))))

(defun eglot-trx-docview-devdocs--docs ()
  "Return the metadata of the documents to search in this buffer."
  (let ((installed (eglot-trx-docview-devdocs--installed)))
    (if (bound-and-true-p devdocs-current-docs)
        (cl-loop for slug in devdocs-current-docs
                 for meta = (cl-find slug installed
                                     :key (lambda (m) (alist-get 'slug m))
                                     :test #'equal)
                 when meta collect meta)
      (when-let* ((regexps (cl-loop for (modes . regexps)
                                    in eglot-trx-docview-devdocs-alist
                                    when (eglot-trx--mode-matches-p
                                          modes major-mode)
                                    append regexps)))
        ;; Newest versions first: "python~3.14" before "python~3.13".
        (sort (cl-remove-if-not
               (lambda (meta)
                 (let ((slug (alist-get 'slug meta)))
                   (cl-some (lambda (re) (string-match-p re slug)) regexps)))
               installed)
              :key (lambda (m) (alist-get 'slug m))
              :lessp (lambda (a b) (string-version-lessp b a)))))))

(defun eglot-trx-docview-devdocs--normalize (name)
  "Return entry NAME without decorations such as a trailing \"()\"."
  (string-trim (replace-regexp-in-string "()\\'" "" name)))

(defun eglot-trx-docview-devdocs--last-component (name)
  "Return the last component of NAME, separated by \".\" or \"::\"."
  (if (string-match "\\(?:\\.\\|::\\)\\([^.:]+\\)\\'" name)
      (match-string 1 name)
    name))

(defun eglot-trx-docview-devdocs--index (meta)
  "Return the index of document META: last name component to entries.
Each entry is (NORMALIZED-NAME . ENTRY), ENTRY an alist with `name',
`path' and `type'."
  (let ((file (eglot-trx-docview-devdocs--index-file meta)))
    (eglot-trx-docview-devdocs--cached
     file
     (lambda ()
       (let ((table (make-hash-table :test #'equal)))
         (cl-loop for entry across (alist-get 'entries (read (current-buffer)))
                  for name = (eglot-trx-docview-devdocs--normalize
                              (alist-get 'name entry))
                  do (push (cons name entry)
                           (gethash (eglot-trx-docview-devdocs--last-component
                                     name)
                                    table)))
         table)))))

(defcustom eglot-trx-docview-devdocs-preload-delay 3
  "Idle seconds after which the DevDocs indexes are read ahead of time.
Reading the index of a document, which can be megabytes, takes a
moment.  When `eglot-trx-docview-mode' is turned on in a buffer that
searches DevDocs documents, the indexes of those documents not read
yet are read once Emacs has been idle this long, one per idle period.
If nil, an index is read when it is first searched."
  :type '(choice (const :tag "When first searched" nil)
                 (number :tag "Idle seconds"))
  :group 'eglot-trx-docview)

(defun eglot-trx-docview-devdocs--index-file (meta)
  "Return the index file of document META."
  (expand-file-name (concat (alist-get 'slug meta) "/index")
                    (eglot-trx-docview-devdocs--dir)))

(defun eglot-trx-docview-devdocs--index-loaded-p (meta)
  "Non-nil if the index of document META has been read and is current."
  (let* ((file (eglot-trx-docview-devdocs--index-file meta))
         (cached (gethash file eglot-trx-docview-devdocs--cache)))
    (and cached
         (equal (car cached)
                (file-attribute-modification-time (file-attributes file))))))

(defvar eglot-trx-docview-devdocs--preload-buffers nil
  "Buffers whose documents' indexes are to be read ahead of time.")

(defvar eglot-trx-docview-devdocs--preload-queue nil
  "Documents (metadata) whose indexes are to be read ahead of time.")

(defvar eglot-trx-docview-devdocs--preload-timer nil
  "The idle timer reading DevDocs indexes ahead of time, or nil.")

(defun eglot-trx-docview-devdocs--preload-schedule (&optional again)
  "Arm the idle timer reading indexes ahead of time, unless it is armed.
If AGAIN, it is to run in the current idle period, if Emacs is idle."
  (when (and eglot-trx-docview-devdocs-preload-delay
             (not eglot-trx-docview-devdocs--preload-timer))
    (setq eglot-trx-docview-devdocs--preload-timer
          (run-with-idle-timer
           (if-let* ((idle (and again (current-idle-time))))
               (time-add idle 0.2)
             eglot-trx-docview-devdocs-preload-delay)
           nil #'eglot-trx-docview-devdocs--preload-step))))

(defun eglot-trx-docview-devdocs--preload-cancel ()
  "Stop reading DevDocs indexes ahead of time."
  (when eglot-trx-docview-devdocs--preload-timer
    (cancel-timer eglot-trx-docview-devdocs--preload-timer))
  (setq eglot-trx-docview-devdocs--preload-timer nil
        eglot-trx-docview-devdocs--preload-buffers nil
        eglot-trx-docview-devdocs--preload-queue nil))

(defun eglot-trx-docview-devdocs--preload-step ()
  "Read one index ahead of time, and schedule reading the next."
  (setq eglot-trx-docview-devdocs--preload-timer nil)
  ;; The buffers' documents, first.
  (dolist (buffer (prog1 eglot-trx-docview-devdocs--preload-buffers
                    (setq eglot-trx-docview-devdocs--preload-buffers nil)))
    (when (buffer-live-p buffer)
      (dolist (meta (ignore-errors
                      (with-current-buffer buffer
                        (eglot-trx-docview-devdocs--docs))))
        (unless (cl-find (alist-get 'slug meta)
                         eglot-trx-docview-devdocs--preload-queue
                         :key (lambda (m) (alist-get 'slug m))
                         :test #'equal)
          (setq eglot-trx-docview-devdocs--preload-queue
                (append eglot-trx-docview-devdocs--preload-queue
                        (list meta)))))))
  (while (and eglot-trx-docview-devdocs--preload-queue
              (eglot-trx-docview-devdocs--index-loaded-p
               (car eglot-trx-docview-devdocs--preload-queue)))
    (pop eglot-trx-docview-devdocs--preload-queue))
  (when-let* ((meta (pop eglot-trx-docview-devdocs--preload-queue)))
    (with-demoted-errors "eglot-trx-docview-devdocs: %S"
      (eglot-trx-docview-devdocs--index meta))
    (when eglot-trx-docview-devdocs--preload-queue
      (eglot-trx-docview-devdocs--preload-schedule t))))

(defun eglot-trx-docview-devdocs--preload-maybe ()
  "Read the indexes of this buffer's documents ahead of time, if apt.
For `eglot-trx-docview-mode-hook'."
  (if (not eglot-trx-docview-mode)
      (setq eglot-trx-docview-devdocs--preload-buffers
            (delq (current-buffer) eglot-trx-docview-devdocs--preload-buffers))
    (when (and eglot-trx-docview-devdocs-preload-delay
               (memq 'devdocs (eglot-trx-docview--buffer-sources))
               (file-directory-p (eglot-trx-docview-devdocs--dir)))
      (cl-pushnew (current-buffer) eglot-trx-docview-devdocs--preload-buffers)
      (eglot-trx-docview-devdocs--preload-schedule))))

(add-hook 'eglot-trx-docview-mode-hook
          #'eglot-trx-docview-devdocs--preload-maybe)

(defun eglot-trx-docview-devdocs--matches (index name)
  "Return the entries of INDEX that NAME designates."
  (let ((last (eglot-trx-docview-devdocs--last-component name)))
    (cl-loop for (entry-name . entry) in (gethash last index)
             when (or (equal entry-name name)
                      (string-suffix-p (concat "." name) entry-name)
                      (string-suffix-p (concat "::" name) entry-name))
             collect (cons entry-name entry))))

(defun eglot-trx-docview-devdocs-lookup (names docs)
  "Return the best entry for NAMES in the documents DOCS, or nil.
NAMES are tried in order; for each, the first of DOCS with matching
entries decides.  An unqualified name must match exactly one entry
there.  The value is (META ENTRY COUNT), COUNT being the number of
entries that matched."
  (cl-loop
   for name in names
   for qualified = (string-match-p "\\.\\|::" name)
   for found = (cl-loop for meta in docs
                        for matches = (eglot-trx-docview-devdocs--matches
                                       (eglot-trx-docview-devdocs--index meta)
                                       name)
                        when matches return (cons meta matches))
   for matches = (cdr found)
   when (and matches (or qualified (null (cdr matches))))
   return (let ((best (car (sort matches
                                 :key (lambda (m) (length (car m)))))))
            (list (car found) (cdr best) (length matches)))))

(defun eglot-trx-docview-devdocs--page (meta path extract done)
  "Parse the page of document META at PATH (no fragment).
EXTRACT, DONE and the value are as for `eglot-trx-docview-parse-html'."
  (let ((file (expand-file-name
               (format "%s/%s.html" (alist-get 'slug meta)
                       (url-hexify-string path))
               (eglot-trx-docview-devdocs--dir))))
    (eglot-trx-docview-parse-html
     (with-temp-buffer
       (insert-file-contents file)
       (buffer-string))
     file extract done)))

(defun eglot-trx-docview-devdocs--extract (dom fragment)
  "Return the part of page DOM to show for FRAGMENT, or nil for all."
  (eglot-trx-docview-prune
   (or (and fragment (eglot-trx-docview-anchor-block dom fragment))
       (eglot-trx-docview-rustdoc-top dom)
       (eglot-trx-docview-page-top dom)
       dom)))

(defun eglot-trx-docview-devdocs--key (payload)
  "Return the key of the DevDocs PAYLOAD: which entry it shows."
  (list (alist-get 'slug (plist-get payload :meta))
        (alist-get 'path (plist-get payload :entry))))

(defun eglot-trx-docview-devdocs--request (subject done)
  "Look up SUBJECT in the buffer's documents, then call DONE.
If the entry found is the one shown, its page is not read again."
  (let ((docs (eglot-trx-docview-devdocs--docs)))
    (if (null docs)
        (progn (funcall done 'ok nil) nil)
      ;; Reading an index takes a moment the first time: not now.
      (let ((buffer (current-buffer))
            (shown eglot-trx-docview-current-key)
            (timer nil)
            (cancel nil))
        (setq timer
              (run-with-timer
               0 nil
               (lambda ()
                 (condition-case err
                     (if-let* (((buffer-live-p buffer))
                               (found (with-current-buffer buffer
                                        (eglot-trx-docview-devdocs-lookup
                                         (plist-get subject :names) docs))))
                         (pcase-let* ((`(,meta ,entry ,count) found)
                                      (path (alist-get 'path entry))
                                      (page (substring
                                             path 0 (string-search "#" path)))
                                      (fragment
                                       (eglot-trx-docview-url-fragment path))
                                      (payload (list :meta meta :entry entry
                                                     :count count)))
                           (if (and shown
                                    (equal shown (eglot-trx-docview-devdocs--key
                                                  payload)))
                               (funcall done 'ok payload)
                             (setq cancel
                                   (eglot-trx-docview-devdocs--page
                                    meta page
                                    (lambda (dom)
                                      (append payload
                                              (list :dom
                                                    (eglot-trx-docview-devdocs--extract
                                                     dom fragment))))
                                    done))))
                       (funcall done 'ok nil))
                   (error (funcall done 'error (error-message-string err)))))))
        (lambda ()
          (cancel-timer timer)
          (when cancel (funcall cancel)))))))

(defun eglot-trx-docview-devdocs--render (payload)
  "Render the DevDocs PAYLOAD of `eglot-trx-docview-devdocs--request'."
  (let* ((meta (plist-get payload :meta))
         (entry (plist-get payload :entry))
         (count (plist-get payload :count))
         (title (concat (alist-get 'name meta)
                        (when-let* ((v (alist-get 'version meta)))
                          (and (not (string-empty-p v)) (concat " " v))))))
    (concat
     (propertize (alist-get 'name entry) 'face 'eglot-trx-docview-title)
     (propertize (format "  (%s%s)" title
                         (if (> count 1) (format ", 1 of %d matches" count) ""))
                 'face 'eglot-trx-docview-note)
     "\n\n"
     (eglot-trx-docview-render-html
      (plist-get payload :dom)
      (format "https://devdocs.io/%s/%s" (alist-get 'slug meta)
              (alist-get 'path entry))))))

(eglot-trx-docview-define-source
 'devdocs
 :title "DevDocs"
 :order 30
 :delay 0.2
 :request #'eglot-trx-docview-devdocs--request
 :key #'eglot-trx-docview-devdocs--key
 :render #'eglot-trx-docview-devdocs--render)

(provide 'eglot-trx-docview-devdocs)
;;; eglot-trx-docview-devdocs.el ends here
