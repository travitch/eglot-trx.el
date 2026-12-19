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

(defvar eglot-trx-docview-python--dist-cache (make-hash-table :test #'equal)
  "Site directories to (MTIME . TABLE); see the function using it.")

(defun eglot-trx-docview-python--dist-info (dir)
  "Return (NAME VERSION . TOP-LEVELS) for the dist-info directory DIR."
  (let* ((base (file-name-nondirectory (directory-file-name dir)))
         (stem (string-remove-suffix ".dist-info" base))
         (split (string-search "-" stem))
         (name (if split (substring stem 0 split) stem))
         (version (and split (substring stem (1+ split))))
         (metadata (expand-file-name "METADATA" dir))
         (top-level (expand-file-name "top_level.txt" dir))
         (record (expand-file-name "RECORD" dir))
         tops)
    (when (file-readable-p metadata)
      (with-temp-buffer
        (insert-file-contents metadata nil 0 4096)
        (when (re-search-forward "^Name: *\\(.+\\)$" nil t)
          (setq name (string-trim (match-string 1))))
        (goto-char (point-min))
        (when (re-search-forward "^Version: *\\(.+\\)$" nil t)
          (setq version (string-trim (match-string 1))))))
    (cond
     ((file-readable-p top-level)
      (with-temp-buffer
        (insert-file-contents top-level)
        (setq tops (split-string (buffer-string) "[\n\r]+" t "[ \t]+"))))
     ((file-readable-p record)
      (with-temp-buffer
        (insert-file-contents record)
        (while (re-search-forward "^\\([^/,\n]+?\\)\\(?:\\.py\\)?[/,]" nil t)
          (let ((top (match-string 1)))
            (unless (or (string-suffix-p ".dist-info" top)
                        (string-prefix-p "__" top)
                        (string-prefix-p "." top)
                        (member top tops))
              (push top tops)))
          (forward-line 1)))))
    (cons name (cons version tops))))

(defun eglot-trx-docview-python-distribution (site top)
  "Return (NAME . VERSION) of the distribution providing TOP in SITE.
SITE is a site-packages directory and TOP a top-level module or
package name.  Return nil if no installed distribution provides it."
  (let* ((mtime (file-attribute-modification-time (file-attributes site)))
         (cached (gethash site eglot-trx-docview-python--dist-cache))
         (table
          (if (and cached (equal (car cached) mtime))
              (cdr cached)
            (let ((table (make-hash-table :test #'equal)))
              (dolist (dir (directory-files site t "\\.dist-info\\'"))
                (pcase-let ((`(,name ,version . ,tops)
                             (eglot-trx-docview-python--dist-info dir)))
                  (dolist (top tops)
                    (puthash top (cons name version) table))))
              (puthash site (cons mtime table)
                       eglot-trx-docview-python--dist-cache)
              table))))
    (gethash top table)))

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
               (if (string-prefix-p "text/markdown" type)
                   (eglot-trx-docview-render-markdown description)
                 description))))))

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
