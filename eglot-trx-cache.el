;;; eglot-trx-cache.el --- Key-value caches with expiration  -*- lexical-binding: t; -*-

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

;; Caches mapping string keys to Lisp values, each entry expiring a
;; given number of seconds after it was stored.
;;
;; The interface is a set of generic functions on cache objects:
;; `eglot-trx-cache-get', `eglot-trx-cache-put',
;; `eglot-trx-cache-remove', `eglot-trx-cache-purge' (drop expired
;; entries), `eglot-trx-cache-clear' and `eglot-trx-cache-close'.
;; Values must be non-nil (nil means a miss) and, for the sqlite
;; backend, printable and readable back (strings, numbers, symbols,
;; lists...).
;;
;; Backends:
;;
;; - `eglot-trx-cache-memory-create': a hash table, lost on exit.
;; - `eglot-trx-cache-sqlite-create': a table in an SQLite database
;;   file, which persists across sessions and may be shared by several
;;   Emacs processes.  Needs Emacs built with SQLite support.
;;
;; `eglot-trx-cache-create' picks the sqlite backend when it is
;; available.  Expired entries are never returned; they are deleted
;; when an sqlite cache is opened, and then every
;; `eglot-trx-cache-purge-interval' seconds, as entries are stored.

;;; Code:

(require 'cl-lib)

;; Only defined in Emacs built with SQLite support.
(declare-function sqlite-open "sqlite.c")
(declare-function sqlite-close "sqlite.c")
(declare-function sqlite-execute "sqlite.c")
(declare-function sqlite-select "sqlite.c")

(defcustom eglot-trx-cache-purge-interval 600
  "Seconds between deletions of the expired entries of a cache."
  :type 'natnum
  :group 'eglot-trx)

;;;; Interface

(cl-defstruct (eglot-trx-cache (:constructor nil) (:copier nil))
  "Base type of caches."
  (last-purge 0))

(cl-defgeneric eglot-trx-cache-get (cache key)
  "Return the value stored under KEY in CACHE, or nil.
Nil means there is no such entry, or it has expired.")

(cl-defgeneric eglot-trx-cache-put (cache key value ttl)
  "Store VALUE under KEY in CACHE for TTL seconds.
VALUE must be non-nil.  An existing entry for KEY is replaced.")

(cl-defgeneric eglot-trx-cache-remove (cache key)
  "Remove the entry for KEY from CACHE, if any.")

(cl-defgeneric eglot-trx-cache-purge (cache)
  "Remove the expired entries of CACHE.")

(cl-defgeneric eglot-trx-cache-clear (cache)
  "Remove all the entries of CACHE.")

(cl-defgeneric eglot-trx-cache-close (cache)
  "Release the resources of CACHE, which is unusable afterwards."
  (ignore cache))

(cl-defmethod eglot-trx-cache-put :after ((cache eglot-trx-cache) &rest _)
  "Purge CACHE if that was not done for `eglot-trx-cache-purge-interval'."
  (when (> (- (float-time) (eglot-trx-cache-last-purge cache))
           eglot-trx-cache-purge-interval)
    (eglot-trx-cache-purge cache)))

(cl-defmethod eglot-trx-cache-purge :after ((cache eglot-trx-cache))
  "Record when CACHE was purged."
  (setf (eglot-trx-cache-last-purge cache) (float-time)))

;;;; In memory

(cl-defstruct (eglot-trx-cache-memory
               (:include eglot-trx-cache)
               (:constructor eglot-trx-cache-memory-create ())
               (:copier nil))
  "A cache in a hash table."
  (table (make-hash-table :test #'equal)))

(cl-defmethod eglot-trx-cache-get ((cache eglot-trx-cache-memory) key)
  "Return the unexpired value of KEY in CACHE, or nil."
  (when-let* ((entry (gethash key (eglot-trx-cache-memory-table cache))))
    (if (> (car entry) (float-time))
        (cdr entry)
      (remhash key (eglot-trx-cache-memory-table cache))
      nil)))

(cl-defmethod eglot-trx-cache-put ((cache eglot-trx-cache-memory) key value ttl)
  "Store VALUE under KEY in CACHE for TTL seconds."
  (puthash key (cons (+ (float-time) ttl) value)
           (eglot-trx-cache-memory-table cache)))

(cl-defmethod eglot-trx-cache-remove ((cache eglot-trx-cache-memory) key)
  "Remove KEY from CACHE."
  (remhash key (eglot-trx-cache-memory-table cache)))

(cl-defmethod eglot-trx-cache-purge ((cache eglot-trx-cache-memory))
  "Remove the expired entries of CACHE."
  (let ((table (eglot-trx-cache-memory-table cache))
        (now (float-time)))
    (maphash (lambda (key entry)
               (when (<= (car entry) now)
                 (remhash key table)))
             table)))

(cl-defmethod eglot-trx-cache-clear ((cache eglot-trx-cache-memory))
  "Remove all the entries of CACHE."
  (clrhash (eglot-trx-cache-memory-table cache)))

;;;; SQLite

(cl-defstruct (eglot-trx-cache-sqlite
               (:include eglot-trx-cache)
               (:constructor eglot-trx-cache-sqlite--make)
               (:copier nil))
  "A cache in a table of an SQLite database."
  file db)

(defun eglot-trx-cache-sqlite-create (file)
  "Return a cache stored in the SQLite database FILE.
FILE and its directory are created if needed.  Signal an error if the
database cannot be opened."
  (unless (sqlite-available-p)
    (error "This Emacs has no SQLite support"))
  (setq file (expand-file-name file))
  (make-directory (file-name-directory file) t)
  (let ((db (or (sqlite-open file) (error "Cannot open %s" file))))
    ;; Other Emacs processes may use the same file: wait for their
    ;; writes rather than fail, and let readers proceed meanwhile.
    (sqlite-execute db "PRAGMA busy_timeout = 2000")
    (ignore-errors (sqlite-select db "PRAGMA journal_mode = WAL"))
    (sqlite-execute db "CREATE TABLE IF NOT EXISTS entries (
key TEXT PRIMARY KEY, value TEXT NOT NULL, expires REAL NOT NULL)")
    (let ((cache (eglot-trx-cache-sqlite--make :file file :db db)))
      (eglot-trx-cache-purge cache)
      cache)))

(defun eglot-trx-cache-sqlite--print (value)
  "Return VALUE printed so that `read' gives it back."
  (let ((print-length nil) (print-level nil)
        (print-escape-newlines nil) (print-circle nil))
    (prin1-to-string value)))

(defun eglot-trx-cache-sqlite--warn (err)
  "Report the database error ERR."
  (message "eglot-trx-cache: %s" (error-message-string err)))

(cl-defmethod eglot-trx-cache-get ((cache eglot-trx-cache-sqlite) key)
  "Return the unexpired value of KEY in CACHE, or nil."
  (condition-case err
      (when-let* ((row (car (sqlite-select
                             (eglot-trx-cache-sqlite-db cache)
                             "SELECT value FROM entries WHERE key = ? AND expires > ?"
                             (list key (float-time))))))
        (car (read-from-string (car row))))
    (error (eglot-trx-cache-sqlite--warn err) nil)))

(cl-defmethod eglot-trx-cache-put ((cache eglot-trx-cache-sqlite) key value ttl)
  "Store VALUE under KEY in CACHE for TTL seconds."
  (condition-case err
      (sqlite-execute (eglot-trx-cache-sqlite-db cache)
                      "INSERT OR REPLACE INTO entries (key, value, expires)
VALUES (?, ?, ?)"
                      (list key (eglot-trx-cache-sqlite--print value)
                            (+ (float-time) ttl)))
    (error (eglot-trx-cache-sqlite--warn err))))

(cl-defmethod eglot-trx-cache-remove ((cache eglot-trx-cache-sqlite) key)
  "Remove KEY from CACHE."
  (condition-case err
      (sqlite-execute (eglot-trx-cache-sqlite-db cache)
                      "DELETE FROM entries WHERE key = ?" (list key))
    (error (eglot-trx-cache-sqlite--warn err))))

(cl-defmethod eglot-trx-cache-purge ((cache eglot-trx-cache-sqlite))
  "Remove the expired entries of CACHE."
  (condition-case err
      (sqlite-execute (eglot-trx-cache-sqlite-db cache)
                      "DELETE FROM entries WHERE expires <= ?"
                      (list (float-time)))
    (error (eglot-trx-cache-sqlite--warn err))))

(cl-defmethod eglot-trx-cache-clear ((cache eglot-trx-cache-sqlite))
  "Remove all the entries of CACHE."
  (condition-case err
      (sqlite-execute (eglot-trx-cache-sqlite-db cache) "DELETE FROM entries")
    (error (eglot-trx-cache-sqlite--warn err))))

(cl-defmethod eglot-trx-cache-close ((cache eglot-trx-cache-sqlite))
  "Close the database of CACHE."
  (when-let* ((db (eglot-trx-cache-sqlite-db cache)))
    (setf (eglot-trx-cache-sqlite-db cache) nil)
    (ignore-errors (sqlite-close db))))

;;;; Choosing a backend

(defun eglot-trx-cache-create (backend file)
  "Return a new cache using BACKEND.
BACKEND is `sqlite', `memory' or `auto', which means `sqlite' if this
Emacs supports it, else `memory'.  FILE is the database file of the
sqlite backend.  If the database cannot be opened, the cache is in
memory instead, and a message says why."
  (if (and (memq backend '(auto sqlite)) (sqlite-available-p))
      (condition-case err
          (eglot-trx-cache-sqlite-create file)
        (error
         (message "eglot-trx: cache in memory, as %s cannot be used: %s"
                  file (error-message-string err))
         (eglot-trx-cache-memory-create)))
    (when (eq backend 'sqlite)
      (message "eglot-trx: no SQLite support; cache in memory"))
    (eglot-trx-cache-memory-create)))

(provide 'eglot-trx-cache)
;;; eglot-trx-cache.el ends here
