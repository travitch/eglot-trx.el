;;; eglot-trx-docview-python.el --- Python documentation for the documentation view  -*- lexical-binding: t; -*-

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

;; Python support for the documentation view, with any language server
;; (ty, zuban, basedpyright...).
;;
;; In Python buffers, the subject of the documentation view gets
;; qualified names: the dotted expression at point (\"os.path.join\"),
;; with import aliases resolved (\"np.array\" after \"import numpy as
;; np\" is \"numpy.array\"), and the module of the definition.  If the
;; definition is in an installed package (under site-packages), the
;; subject also gets the package's :distribution and
;; :distribution-version, read from its dist-info directory.
;;
;; The `pypi' source shows that distribution's page on PyPI: its
;; summary, links and description.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'eglot)
(require 'eglot-trx)
(require 'eglot-trx-docview)

(defcustom eglot-trx-docview-pypi-description t
  "Whether the `pypi' section includes the package's description.
The description is the project's README, which can be long."
  :type 'boolean
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-pypi-description-max 20000
  "The most characters of a package's description the `pypi' section shows.
Longer descriptions are cut, with a note.  If nil, there is no limit."
  :type '(choice (const :tag "No limit" nil) natnum)
  :group 'eglot-trx-docview)

(defun eglot-trx-docview-python--python-buffer-p ()
  "Non-nil if the current buffer is a Python buffer."
  (derived-mode-p 'python-mode 'python-ts-mode 'python-base-mode))

;;;; Names

(defun eglot-trx-docview-python--imports ()
  "Return the import aliases of the buffer: an alist (NAME . QUALIFIED).
\"import numpy as np\" gives (\"np\" . \"numpy\") and \"from os import
path\" gives (\"path\" . \"os.path\")."
  (let (aliases)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (while (re-search-forward
                (concat "^[ \t]*import[ \t]+\\([[:alnum:]_.]+\\)"
                        "[ \t]+as[ \t]+\\([[:alnum:]_]+\\)")
                nil t)
          (push (cons (match-string-no-properties 2)
                      (match-string-no-properties 1))
                aliases))
        (goto-char (point-min))
        (while (re-search-forward
                "^[ \t]*from[ \t]+\\([[:alnum:]_.]+\\)[ \t]+import[ \t]+(?"
                nil t)
          (let ((module (match-string-no-properties 1))
                (end (save-excursion
                       (if (eq (char-before) ?\()
                           (progn (ignore-errors (backward-char)
                                                 (forward-sexp))
                                  (point))
                         (line-end-position)))))
            (while (re-search-forward
                    (concat "\\([[:alnum:]_]+\\)"
                            "\\(?:[ \t\n]+as[ \t\n]+\\([[:alnum:]_]+\\)\\)?")
                    end t)
              (push (cons (or (match-string-no-properties 2)
                              (match-string-no-properties 1))
                          (concat module "." (match-string-no-properties 1)))
                    aliases))))))
    aliases))

(defun eglot-trx-docview-python--dotted-at-point ()
  "Return the dotted name ending with the symbol at point, or nil.
For point on \"join\" in \"os.path.join(...)\", \"os.path.join\"."
  (when-let* ((bounds (bounds-of-thing-at-point 'symbol)))
    (save-excursion
      (goto-char (cdr bounds))
      (skip-chars-backward "[:alnum:]_.")
      (skip-chars-forward ".")
      (let ((name (buffer-substring-no-properties (point) (cdr bounds))))
        (and (not (string-empty-p name)) name)))))

(defun eglot-trx-docview-python--expand (name aliases)
  "Return NAME with its first component replaced per ALIASES, or nil."
  (let* ((parts (split-string name "\\."))
         (qualified (cdr (assoc (car parts) aliases))))
    (and qualified
         (string-join (cons qualified (cdr parts)) "."))))

;;;; Distributions

(defun eglot-trx-docview-python-split-site (file)
  "Split FILE in site-packages into (SITE-DIR . MODULE), or nil.
MODULE is the dotted module name of FILE."
  (when (string-match "\\`\\(.*/\\(?:site\\|dist\\)-packages\\)/\\(.+\\)\\'"
                      file)
    (let* ((site (match-string 1 file))
           (rel (file-name-sans-extension (match-string 2 file)))
           (parts (split-string rel "/" t)))
      (when (equal (car (last parts)) "__init__")
        (setq parts (butlast parts)))
      (cons site (string-join parts ".")))))

(defcustom eglot-trx-docview-python-site-check-interval 5
  "Seconds during which a site-packages directory is not checked again.
Installed distributions are looked up in a table, built as needed,
which is discarded when the directory changes (after a pip install,
say); checking whether it did is done at most this often.  Remote
directories are checked at most every
`eglot-trx-docview-python-remote-site-check-interval' seconds."
  :type 'number
  :group 'eglot-trx-docview)

(defcustom eglot-trx-docview-python-remote-site-check-interval 60
  "Seconds during which a remote site-packages directory is not checked.
Like `eglot-trx-docview-python-site-check-interval', for directories
accessed with TRAMP."
  :type 'number
  :group 'eglot-trx-docview)

(cl-defstruct (eglot-trx-docview-python--site
               (:constructor eglot-trx-docview-python--make-site)
               (:copier nil))
  "What is known of the distributions installed in a site directory."
  mtime                                 ; of the directory
  checked                               ; float-time of the last check
  (tops (make-hash-table :test #'equal)) ; top-level name to dist-info dir
  (dists (make-hash-table :test #'equal)) ; dist-info dir to (NAME . VERSION)
  unread                ; dist-info dirs whose top_level.txt is unread
  records)              ; dist-info dirs without it, whose RECORD is unread

(defvar eglot-trx-docview-python--dist-cache (make-hash-table :test #'equal)
  "Site directories to their `eglot-trx-docview-python--site'.")

(defun eglot-trx-docview-python--site-state (site)
  "Return the `eglot-trx-docview-python--site' of directory SITE.
It is made anew if SITE changed, which is checked at most every
`eglot-trx-docview-python-site-check-interval' seconds."
  (let ((state (gethash site eglot-trx-docview-python--dist-cache))
        (now (float-time)))
    (when (or (null state)
              (>= (- now (eglot-trx-docview-python--site-checked state))
                  (if (file-remote-p site)
                      eglot-trx-docview-python-remote-site-check-interval
                    eglot-trx-docview-python-site-check-interval)))
      (let ((mtime (file-attribute-modification-time (file-attributes site))))
        (if (and state (equal mtime (eglot-trx-docview-python--site-mtime state)))
            (setf (eglot-trx-docview-python--site-checked state) now)
          (setq state (eglot-trx-docview-python--make-site
                       :mtime mtime :checked now
                       :unread (and mtime
                                    (directory-files site t "\\.dist-info\\'"))))
          (puthash site state eglot-trx-docview-python--dist-cache))))
    state))

(defun eglot-trx-docview-python--normalize (name)
  "Return distribution or module NAME normalized for comparison."
  (replace-regexp-in-string "[-_.]+" "_" (downcase name)))

(defun eglot-trx-docview-python--stem-name (dir)
  "Return the distribution name and version in dist-info DIR's name.
The value is (NAME . VERSION), VERSION being nil if absent."
  (let* ((base (file-name-nondirectory (directory-file-name dir)))
         (stem (string-remove-suffix ".dist-info" base))
         (split (string-search "-" stem)))
    (cons (if split (substring stem 0 split) stem)
          (and split (substring stem (1+ split))))))

(defun eglot-trx-docview-python--likely-first (top dirs)
  "Return DIRS, those named like the distribution of TOP first."
  (let ((name (eglot-trx-docview-python--normalize top)))
    (cl-flet ((likely (dir)
                (equal name (eglot-trx-docview-python--normalize
                             (car (eglot-trx-docview-python--stem-name dir))))))
      (append (cl-remove-if-not #'likely dirs) (cl-remove-if #'likely dirs)))))

(defun eglot-trx-docview-python--name-version (dir)
  "Return (NAME . VERSION) of the distribution of dist-info directory DIR.
They are read from its METADATA, or else its name."
  (let* ((stem (eglot-trx-docview-python--stem-name dir))
         (name (car stem))
         (version (cdr stem))
         (metadata (expand-file-name "METADATA" dir)))
    (when (file-readable-p metadata)
      (with-temp-buffer
        (insert-file-contents metadata nil 0 4096)
        (when (re-search-forward "^Name: *\\(.+\\)$" nil t)
          (setq name (string-trim (match-string 1))))
        (goto-char (point-min))
        (when (re-search-forward "^Version: *\\(.+\\)$" nil t)
          (setq version (string-trim (match-string 1))))))
    (cons name version)))

(defun eglot-trx-docview-python--top-level (dir)
  "Return the names in DIR's top_level.txt, or `none' if it has none."
  (let ((file (expand-file-name "top_level.txt" dir)))
    (if (not (file-readable-p file))
        'none
      (with-temp-buffer
        (insert-file-contents file)
        (split-string (buffer-string) "[\n\r]+" t "[ \t]+")))))

(defun eglot-trx-docview-python--record-tops (dir)
  "Return the top-level names of the files in DIR's RECORD."
  (let ((file (expand-file-name "RECORD" dir))
        tops)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (while (re-search-forward "^\\([^/,\n]+?\\)\\(?:\\.py\\)?[/,]" nil t)
          (let ((top (match-string 1)))
            (unless (or (string-suffix-p ".dist-info" top)
                        (string-prefix-p "__" top)
                        (string-prefix-p "." top)
                        (member top tops))
              (push top tops)))
          (forward-line 1))))
    tops))

(defun eglot-trx-docview-python-distribution (site top)
  "Return (NAME . VERSION) of the distribution providing TOP in SITE.
SITE is a site-packages directory and TOP a top-level module or
package name.  Return nil if no installed distribution provides it.

The dist-info directories are only read until one provides TOP, those
named like TOP first: their top_level.txt, then the RECORD of those
without one."
  (let* ((state (eglot-trx-docview-python--site-state site))
         (tops (eglot-trx-docview-python--site-tops state)))
    (cl-flet ((add (dir names)
                (dolist (name names)
                  (unless (gethash name tops)
                    (puthash name dir tops)))))
      (unless (gethash top tops)
        (setf (eglot-trx-docview-python--site-unread state)
              (eglot-trx-docview-python--likely-first
               top (eglot-trx-docview-python--site-unread state)))
        (while (and (eglot-trx-docview-python--site-unread state)
                    (not (gethash top tops)))
          (let* ((dir (pop (eglot-trx-docview-python--site-unread state)))
                 (names (eglot-trx-docview-python--top-level dir)))
            (if (eq names 'none)
                (setf (eglot-trx-docview-python--site-records state)
                      (nconc (eglot-trx-docview-python--site-records state)
                             (list dir)))
              (add dir names))))
        (unless (gethash top tops)
          (setf (eglot-trx-docview-python--site-records state)
                (eglot-trx-docview-python--likely-first
                 top (eglot-trx-docview-python--site-records state)))
          (while (and (eglot-trx-docview-python--site-records state)
                      (not (gethash top tops)))
            (let ((dir (pop (eglot-trx-docview-python--site-records state))))
              (add dir (eglot-trx-docview-python--record-tops dir))))))
      (when-let* ((dir (gethash top tops)))
        (let ((dists (eglot-trx-docview-python--site-dists state)))
          (or (gethash dir dists)
              (puthash dir (eglot-trx-docview-python--name-version dir)
                       dists)))))))

;;;; Subject

(defun eglot-trx-docview-python--subject (subject done)
  "Add Python names and the distribution to SUBJECT, then call DONE."
  (when (eglot-trx-docview-python--python-buffer-p)
    (let* ((symbol (plist-get subject :symbol))
           (aliases (eglot-trx-docview-python--imports))
           (dotted (eglot-trx-docview-python--dotted-at-point))
           (definition (car (plist-get subject :definitions)))
           (file (and definition
                      (eglot-uri-to-path (plist-get definition :uri))))
           (site (and file (eglot-trx-docview-python-split-site file))))
      (when site
        (let* ((module (cdr site))
               (dist (eglot-trx-docview-python-distribution
                      (car site) (car (split-string module "\\.")))))
          (setq subject (plist-put subject :module module))
          (when dist
            (setq subject (plist-put subject :distribution (car dist)))
            (setq subject (plist-put subject :distribution-version
                                     (cdr dist))))))
      (setq subject
            (eglot-trx-docview-add-names
             subject
             (and dotted (eglot-trx-docview-python--expand dotted aliases))
             (and dotted (string-search "." dotted) dotted)
             (and symbol (plist-get subject :module)
                  (concat (plist-get subject :module) "." symbol))))))
  (funcall done subject)
  nil)

(add-hook 'eglot-trx-docview-subject-functions
          #'eglot-trx-docview-python--subject)

;;;; The `pypi' source

(defun eglot-trx-docview-python--pypi-url (name version)
  "Return the PyPI JSON API URL for distribution NAME at VERSION."
  (if version
      (format "https://pypi.org/pypi/%s/%s/json"
              (url-hexify-string name) (url-hexify-string version))
    (format "https://pypi.org/pypi/%s/json" (url-hexify-string name))))

(defun eglot-trx-docview-python--pypi-request (subject done)
  "Fetch the PyPI metadata of SUBJECT's distribution, then call DONE."
  (if-let* ((name (plist-get subject :distribution)))
      (eglot-trx-docview-fetch
       (eglot-trx-docview-python--pypi-url
        name (plist-get subject :distribution-version))
       (lambda (status body)
         (if (not (and (eq status 'ok) body))
             (funcall done status body)
           (condition-case err
               (funcall done 'ok
                        (plist-get (json-parse-string
                                    body :object-type 'plist
                                    :null-object nil :false-object nil)
                                   :info))
             (error (funcall done 'error (error-message-string err)))))))
    (funcall done 'ok nil)
    nil))

(defun eglot-trx-docview-python--link (label url)
  "Return a button labelled LABEL that browses URL."
  (buttonize label #'browse-url url url))

(defun eglot-trx-docview-python--pypi-render (info)
  "Render the PyPI project INFO, a plist."
  (let* ((name (plist-get info :name))
         (version (plist-get info :version))
         (summary (plist-get info :summary))
         (urls (plist-get info :project_urls))
         (description (plist-get info :description))
         (type (or (plist-get info :description_content_type) "")))
    (concat
     (propertize (concat name (and version (concat " " version)))
                 'face 'eglot-trx-docview-title)
     (and summary (not (string-empty-p summary)) (concat " — " summary))
     "\n"
     (eglot-trx-docview-python--link
      "PyPI" (or (plist-get info :project_url)
                 (format "https://pypi.org/project/%s/" name)))
     (cl-loop for (key url) on urls by #'cddr
              concat (concat " · " (eglot-trx-docview-python--link
                                    (substring (symbol-name key) 1) url)))
     "\n"
     (when (and eglot-trx-docview-pypi-description description
                (not (string-empty-p (string-trim description))))
       (concat "\n"
               (eglot-trx-docview-python--description
                (list name version type eglot-trx-docview-pypi-description-max)
                description type))))))

(defconst eglot-trx-docview-python--descriptions-max 8
  "The most rendered descriptions kept in a short memory.")

(defvar eglot-trx-docview-python--descriptions nil
  "Rendered PyPI descriptions, most recent first: an alist (KEY . TEXT).")

(defun eglot-trx-docview-python--description (key description type)
  "Return the PyPI DESCRIPTION, of content TYPE, rendered.
It is cut to `eglot-trx-docview-pypi-description-max' characters.  The
result is remembered under KEY."
  (if-let* ((known (assoc key eglot-trx-docview-python--descriptions)))
      (cdr known)
    (let* ((max eglot-trx-docview-pypi-description-max)
           (cut (and max (> (length description) max)))
           (text (if cut (substring description 0 max) description))
           (rendered
            (concat (if (string-prefix-p "text/markdown" type)
                        (eglot-trx-docview-render-markdown text)
                      text)
                    (and cut
                         (propertize
                          (format "\n\n[Description cut at %d of %d characters]"
                                  max (length description))
                          'face 'eglot-trx-docview-note)))))
      (push (cons key rendered) eglot-trx-docview-python--descriptions)
      (when-let* ((tail (nthcdr (1- eglot-trx-docview-python--descriptions-max)
                                eglot-trx-docview-python--descriptions)))
        (setcdr tail nil))
      rendered)))

(eglot-trx-docview-define-source
 'pypi
 :title "PyPI"
 :order 40
 :delay 0.3
 :request #'eglot-trx-docview-python--pypi-request
 :key (lambda (info) (list (plist-get info :name) (plist-get info :version)))
 :render #'eglot-trx-docview-python--pypi-render)

(provide 'eglot-trx-docview-python)
;;; eglot-trx-docview-python.el ends here
