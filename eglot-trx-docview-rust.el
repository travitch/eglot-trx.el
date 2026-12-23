;;; eglot-trx-docview-rust.el --- Rust documentation for the documentation view  -*- lexical-binding: t; -*-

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

;; Rust support for the documentation view.
;;
;; With rust-analyzer, the subject of the documentation view gets the
;; item's documentation URLs (rust-analyzer's experimental/externalDocs
;; request) as :external-docs, the crate as :crate and :crate-version,
;; and qualified names derived from the URL (\"std::...::HashMap::new\",
;; \"HashMap::new\"), which the `devdocs' source looks up.
;;
;; The `docs-rs' source shows the item's rustdoc page, narrowed to the
;; item: from docs.rs for crates, doc.rust-lang.org for the standard
;; library, or the local copy that `cargo doc' or rustup made if it
;; exists (see `eglot-trx-docview-rust-prefer-local').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-expand)
(require 'eglot)
(require 'eglot-trx)
(require 'eglot-trx-docview)

(defcustom eglot-trx-docview-rust-prefer-local t
  "If non-nil, read local rustdoc pages when they exist.
rust-analyzer knows where `cargo doc' and rustup put HTML documentation;
if the file is missing, or this is nil, the web page is fetched."
  :type 'boolean
  :group 'eglot-trx-docview)

(defun eglot-trx-docview-rust-parse-url (url)
  "Return what the rustdoc URL documents, as a plist, or nil.
The plist has :crate, :version (nil for the standard library), :path
\(the module path, a list), :kind (\"struct\", ..., or nil for a module),
:item and :member (from the fragment, such as \"new\" for
\"#method.new\")."
  (when (and url
             (string-match
              (concat "\\`https?://\\(?:docs\\.rs/[^/]+/\\([^/]+\\)"
                      "\\|doc\\.rust-lang\\.org/[^/]+\\)"
                      "/\\([^#]*\\)\\(?:#\\(.*\\)\\)?\\'")
              url))
    (let* ((version (match-string 1 url))
           (fragment (match-string 3 url))
           (parts (split-string (match-string 2 url) "/" t))
           (file (car (last parts)))
           (dirs (butlast parts)))
      (when dirs
        (let ((item (and (string-match "\\`\\([a-z]+\\)\\.\\(.+\\)\\.html\\'"
                                       file)
                         (cons (match-string 1 file) (match-string 2 file)))))
          (list :crate (car dirs)
                :version version
                :path dirs
                :kind (car item)
                :item (cdr item)
                :member (and fragment
                             (string-match "\\`[a-z]+\\.\\(.+\\)\\'" fragment)
                             (match-string 1 fragment))))))))

(defun eglot-trx-docview-rust-names (parsed)
  "Return lookup names, most qualified first, for PARSED.
PARSED is a plist from `eglot-trx-docview-rust-parse-url'."
  (let* ((path (plist-get parsed :path))
         (item (plist-get parsed :item))
         (member (plist-get parsed :member))
         (tail (delq nil (list item member))))
    (if (null tail)
        (list (string-join path "::"))
      (delete-dups
       (delq nil
             (list (string-join (append path tail) "::")
                   (string-join tail "::")
                   item))))))

(defun eglot-trx-docview-rust--add (subject docs)
  "Return SUBJECT with the externalDocs result DOCS added."
  (let* ((docs (if (stringp docs) (list :web docs) docs))
         (parsed (eglot-trx-docview-rust-parse-url (plist-get docs :web))))
    (when (plist-get docs :web)
      (setq subject (plist-put subject :external-docs docs)))
    (when parsed
      (setq subject (plist-put subject :crate (plist-get parsed :crate)))
      (setq subject (plist-put subject :crate-version
                               (plist-get parsed :version)))
      (setq subject (apply #'eglot-trx-docview-add-names subject
                           (eglot-trx-docview-rust-names parsed))))
    subject))

(defun eglot-trx-docview-rust--subject (subject done)
  "Add rust-analyzer's documentation URLs to SUBJECT, then call DONE."
  (let ((server (plist-get subject :server)))
    (if (not (and server
                  (eglot-trx-server-capable server :experimental
                                            :externalDocs)))
        (progn (funcall done subject) nil)
      (let ((alive t))
        (eglot-trx-docview-lsp-request
         server :experimental/externalDocs (eglot--TextDocumentPositionParams)
         (lambda (docs)
           (when alive
             (funcall done (if docs
                               (eglot-trx-docview-rust--add subject docs)
                             subject)))))
        (lambda () (setq alive nil))))))

(add-hook 'eglot-trx-docview-subject-functions #'eglot-trx-docview-rust--subject)

;;;; The `docs-rs' source

(defun eglot-trx-docview-rust--url (docs)
  "Return the URL to read for the externalDocs plist DOCS, or nil."
  (let ((local (plist-get docs :local)))
    (if (and local eglot-trx-docview-rust-prefer-local
             (file-exists-p (eglot-uri-to-path
                             (eglot-trx-docview--strip-fragment local))))
        local
      (plist-get docs :web))))

(defun eglot-trx-docview-rust--redirect (html url)
  "Return the target of HTML's meta refresh, relative to URL, or nil.
rustdoc writes such pages for items re-exported from private modules.
The fragment of URL is kept."
  (when (string-match
         "<meta http-equiv=\"refresh\" content=\"0;URL=\\([^\"]+\\)\"" html)
    (let ((target (url-expand-file-name
                   (match-string 1 html)
                   (eglot-trx-docview--strip-fragment url)))
          (fragment (eglot-trx-docview-url-fragment url)))
      (if (and fragment (not (string-search "#" target)))
          (concat target "#" fragment)
        target))))

(defun eglot-trx-docview-rust--fetch (url done &optional hops)
  "Fetch the rustdoc page URL, following redirections, then call DONE.
DONE gets STATUS and (URL . HTML).  HOPS counts redirections so far.
Return a canceller."
  (let ((cancel nil) (alive t))
    (setq cancel
          (eglot-trx-docview-fetch
           url
           (lambda (status body)
             (when alive
               (let ((target (and (eq status 'ok) body
                                  (< (or hops 0) 3)
                                  (eglot-trx-docview-rust--redirect body url))))
                 (if target
                     (setq cancel (eglot-trx-docview-rust--fetch
                                   target done (1+ (or hops 0))))
                   (funcall done status (and body (cons url body)))))))))
    (lambda ()
      (setq alive nil)
      (when cancel (funcall cancel)))))

(defun eglot-trx-docview-rust--source-key (url)
  "Return the key of the page read for URL: URL and, if local, its mtime."
  (list url
        (and (string-prefix-p "file:" url)
             (file-attribute-modification-time
              (file-attributes (eglot-uri-to-path
                                (eglot-trx-docview--strip-fragment url)))))))

(defun eglot-trx-docview-rust--request (subject done)
  "Fetch the rustdoc page of SUBJECT's :external-docs, then call DONE.
If that page is the one shown, unchanged, it is not read again."
  (if-let* ((url (eglot-trx-docview-rust--url
                  (plist-get subject :external-docs))))
      (let ((key (eglot-trx-docview-rust--source-key url)))
        (if (and eglot-trx-docview-current-key
                 (equal key eglot-trx-docview-current-key))
            (progn (funcall done 'ok (list :source key)) nil)
          (eglot-trx-docview-rust--fetch
           url
           (lambda (status data)
             (if (not (and (eq status 'ok) data))
                 (funcall done status data)
               (condition-case err
                   (let* ((url (car data))
                          (dom (eglot-trx-docview-parse-html
                                (cdr data)
                                (eglot-trx-docview--strip-fragment url)))
                          (fragment (eglot-trx-docview-url-fragment url)))
                     (funcall done 'ok
                              (when-let* ((part (or (and fragment
                                                         (eglot-trx-docview-anchor-block
                                                          dom fragment))
                                                    (eglot-trx-docview-rustdoc-top
                                                     dom))))
                                (list :url url :source key
                                      :dom (eglot-trx-docview-prune part)))))
                 (error (funcall done 'error (error-message-string err)))))))))
    (funcall done 'ok nil)
    nil))

(defun eglot-trx-docview-rust--describe-url (url)
  "Return a short description of where the rustdoc page URL is."
  (cond ((string-prefix-p "file:" url) "local documentation")
        ((string-match "\\`https?://\\([^/]+\\)" url) (match-string 1 url))
        (t url)))

(defun eglot-trx-docview-rust--render (payload)
  "Render the rustdoc PAYLOAD of `eglot-trx-docview-rust--request'."
  (let ((url (plist-get payload :url)))
    (concat (propertize (eglot-trx-docview-rust--describe-url url)
                        'face 'eglot-trx-docview-note)
            "\n\n"
            (eglot-trx-docview-render-html (plist-get payload :dom) url))))

(eglot-trx-docview-define-source
 'docs-rs
 :title "Rust documentation"
 :order 20
 :delay 0.3
 :request #'eglot-trx-docview-rust--request
 :key (lambda (payload) (plist-get payload :source))
 :render #'eglot-trx-docview-rust--render)

(provide 'eglot-trx-docview-rust)
;;; eglot-trx-docview-rust.el ends here
