;;; eglot-trx-unzip.el --- Extract files of archives in a sandbox  -*- lexical-binding: t; -*-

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

;; Archives, such as -javadoc.jar files, are downloaded, and unzip is an
;; old C program.  `eglot-trx-unzip' runs it in a sandbox of its own, the
;; profile `eglot-trx-unzip': it sees the system's libraries, its
;; program and the one archive, writes to its standard output only, and
;; has neither network access nor subprocesses.

;;; Code:

(require 'cl-lib)
(require 'quicksand-run)
(require 'eglot-trx-sandbox)

(defcustom eglot-trx-unzip-max-size (* 32 1024 1024)
  "The size in bytes of the largest file extracted from an archive.
Small archives can have files of any size."
  :type 'natnum
  :group 'eglot-trx-sandbox)

(quicksand-define-profile 'eglot-trx-unzip
  :base 'minimal
  :read '(libraries)
  :environment '("LANG=C.UTF-8")
  :memory (* 512 1024 1024)
  ;; Not enforced on macOS; see `eglot-trx-html-parser'.
  :accept '(hidden-files jit memory))

(defun eglot-trx-unzip (program archive patterns done)
  "Extract the first of PATTERNS that is in ARCHIVE, with PROGRAM.
PROGRAM is one like unzip, and each of PATTERNS the name of a file in
ARCHIVE, or a wildcard.  Then call DONE with STATUS and DATA: `ok' and the
contents, a unibyte string, or nil if there is no such file or it is
empty; or `error' and a message.

Return a function that cancels this.  DONE is never called before this
returns.  Signal an error if PROGRAM cannot be started."
  (let* ((archive (expand-file-name archive))
         (file (or (executable-find program)
                   (error "Program `%s' not found: it is needed to read %s"
                          program archive)))
         (cancel nil))
    (cl-labels
        ((run (patterns)
           (setq cancel
                 (quicksand-run
                  'eglot-trx-unzip (list file "-p" archive (car patterns))
                  (lambda (status output errors)
                    (cond
                     ;; 1 is for warnings, but also what bubblewrap gives
                     ;; if it fails.
                     ((and (memq status '(0 1)) (not (string-empty-p output)))
                      (funcall done 'ok output))
                     ;; 11: there is no such file.
                     ((not (memq status '(0 11)))
                      (funcall done 'error
                               (quicksand-run-describe
                                (format "%s, reading %s," program
                                        (file-name-nondirectory archive))
                                status errors)))
                     ((null (cdr patterns)) (funcall done 'ok nil))
                     (t (condition-case err
                            (run (cdr patterns))
                          (error (funcall done 'error
                                          (error-message-string err)))))))
                  :read (list file archive)
                  :max-size eglot-trx-unzip-max-size))))
      (run patterns))
    (lambda () (funcall cancel))))

(provide 'eglot-trx-unzip)
;;; eglot-trx-unzip.el ends here
