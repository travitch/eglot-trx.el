;;; eglot-trx-ignores.el --- Language-aware ignored directories for projects  -*- lexical-binding: t; -*-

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

;; Computes, for a project, the directories that hold build artifacts,
;; dependencies and caches (target/, node_modules/, .venv/, ...), from
;; the languages found in it, and makes project.el skip them.
;;
;; Two questions are kept apart:
;;
;; - Where are the language roots (/subroots/) of the project?  The
;;   project root, and directories found by the functions of
;;   `eglot-trx-ignores-subroot-functions' (an explicit list, Git
;;   submodules, a bounded scan for marker files), or by a method of
;;   `eglot-trx-ignores-subroots' for a custom project backend.
;;
;; - What does a subroot ignore?  Rules (`eglot-trx-ignores-rules',
;;   added to `eglot-trx-ignores-default-rules') map marker files such
;;   as Cargo.toml to patterns relative to the directory containing
;;   them.  A nested repository's own ignore file is used too.
;;
;; The resolver needs only project.el.  `eglot-trx-ignores-mode' makes
;; `project-files' and `project-ignores' use it, and the `ignores'
;; extension (eglot-trx-ignores-eglot.el) uses it in Eglot's file
;; watches.  See docs/IgnoreFiles.org.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)

(declare-function vc-call-backend "vc" (backend function-name &rest args))
(declare-function vc-responsible-backend "vc" (file &optional no-error))

(defgroup eglot-trx-ignores nil
  "Language-aware ignored directories for projects."
  :group 'eglot-trx
  :prefix "eglot-trx-ignores-")

;;;; Rules

(defvar eglot-trx-ignores-default-rules
  '(("Cargo.toml" "./target/")
    ("package.json"
     "node_modules/" "./dist/" "./coverage/" ".next/" ".nuxt/" ".turbo/"
     ".parcel-cache/" ".svelte-kit/")
    (("pyproject.toml" "setup.py" "setup.cfg" "requirements.txt")
     "__pycache__/" ".venv/" "./venv/" ".tox/" ".nox/" ".mypy_cache/"
     ".pytest_cache/" ".ruff_cache/" ".hypothesis/" "*.egg-info/"
     "./build/" "./dist/")
    (("pom.xml" "build.gradle" "build.gradle.kts" "settings.gradle"
      "settings.gradle.kts" "build.sbt")
     "./target/" "./build/" ".gradle/")
    ("go.mod" "./vendor/")
    (("CMakeLists.txt" "meson.build" "compile_commands.json")
     "./build/" "cmake-build-*/" ".cache/clangd/")
    (("dune-project" "dune") "./_build/")
    ("mix.exs" "./_build/" "./deps/")
    ("*.cabal" "./dist-newstyle/" ".stack-work/")
    ("stack.yaml" ".stack-work/"))
  "Ignore rules maintained by eglot-trx; see `eglot-trx-ignores-rules'.
Add rules, or remove patterns from these, with `eglot-trx-ignores-rules'
rather than changing this variable, so that later versions' defaults
are still used.")

(defun eglot-trx-ignores--clear-cache-on-set (sym val)
  "Set SYM to VAL and forget computed ignores."
  (set-default-toplevel-value sym val)
  (when (fboundp 'eglot-trx-ignores--clear-cache)
    (eglot-trx-ignores--clear-cache)))

(defcustom eglot-trx-ignores-rules nil
  "Rules for ignored directories, added to `eglot-trx-ignores-default-rules'.
A list of (MARKERS . PATTERNS).

MARKERS says which directories of a project the rule applies to:
  - a file name glob, such as \"Cargo.toml\" or \"*.cabal\": the
    directories containing a matching file;
  - a function of a directory name, returning non-nil if the rule
    applies to it;
  - a list of these: directories matching any of them;
  - t: every subroot of the project (see `eglot-trx-ignores-subroots'),
    without making any directory a subroot.

PATTERNS are globs in the format of `project-ignores', relative to the
directory the rule applies to: \"./target/\" is its target/
subdirectory, \"node_modules/\" any node_modules directory in the
project, a trailing / matches directories only.  \"!PAT\" removes the
pattern PAT where the rule applies, e.g. (t \"!./build/\") keeps the
build/ directories the defaults ignore.  Instead of a list of
patterns, or in it, a function of the directory may return a list of
patterns.

A directory matching a rule other than a t rule is a subroot, so its
subdirectories are searched for markers too (see
`eglot-trx-ignores-scan-depth')."
  :type '(repeat
          (cons :tag "Rule"
                (choice :tag "Markers"
                        (const :tag "Every subroot" t)
                        (string :tag "File name glob")
                        (function :tag "Predicate")
                        (repeat (choice (string :tag "File name glob")
                                        (function :tag "Predicate"))))
                (choice :tag "Patterns"
                        (function :tag "Function")
                        (repeat (choice (string :tag "Pattern")
                                        (function :tag "Function"))))))
  :set #'eglot-trx-ignores--clear-cache-on-set)

(defun eglot-trx-ignores--string-list-p (val)
  "Non-nil if VAL is a list of strings."
  (and (listp val) (cl-every #'stringp val)))

(defcustom eglot-trx-ignores-extra nil
  "Additional ignore patterns for a project, relative to its root.
In the format of `project-ignores'; \"!PAT\" removes PAT from those the
rules give.  Usually set in the project's .dir-locals.el.  Unlike
`project-vc-ignores', which is also used, setting it in a project does
not discard the patterns of the rules."
  :type '(repeat string)
  :safe #'eglot-trx-ignores--string-list-p
  :set #'eglot-trx-ignores--clear-cache-on-set)

;;;; Subroots

(defcustom eglot-trx-ignores-subroots nil
  "Directories of a project to evaluate the rules in, besides its root.
Globs relative to the project root, such as \"services/*/\".  Usually
set in the .dir-locals.el of a project spanning several repositories.
See `eglot-trx-ignores-subroot-functions'."
  :type '(repeat string)
  :safe #'eglot-trx-ignores--string-list-p
  :set #'eglot-trx-ignores--clear-cache-on-set)

(defcustom eglot-trx-ignores-scan-depth 2
  "How many directory levels below a project's root to search for markers.
Directories containing a marker of a rule (see `eglot-trx-ignores-rules')
or a version control repository become subroots.  The search skips
directories whose name starts with a dot, and those already ignored.
0 disables it.  Can be set per project in .dir-locals.el."
  :type 'natnum
  :safe #'natnump
  :set #'eglot-trx-ignores--clear-cache-on-set)

(defcustom eglot-trx-ignores-remote-scan-depth 1
  "The most directory levels to search for markers in remote projects.
In projects on remote hosts (see `file-remote-p'), the scan for markers
goes no deeper than this, or `eglot-trx-ignores-scan-depth' if lower,
since each directory listed costs a round trip.  nil for no limit."
  :type '(choice (const :tag "No limit" nil) natnum)
  :set #'eglot-trx-ignores--clear-cache-on-set)

(defcustom eglot-trx-ignores-cache-timeout 60
  "Seconds for which a project's computed ignores are reused.
After that, they are still used, but computed again when Emacs is idle
\(see `eglot-trx-ignores-recompute-delay'); if that changes them,
`eglot-trx-ignores-refresh-hook' runs.  \\[eglot-trx-ignores-refresh]
forgets them at once."
  :type 'number)

(defcustom eglot-trx-ignores-remote-cache-timeout 600
  "Like `eglot-trx-ignores-cache-timeout', for projects on remote hosts."
  :type 'number)

(defcustom eglot-trx-ignores-recompute-delay 2
  "Seconds of idleness after which expired ignores are computed again."
  :type 'number)

(defvar eglot-trx-ignores-subroot-functions
  '(eglot-trx-ignores-subroots-root
    eglot-trx-ignores-subroots-explicit
    eglot-trx-ignores-subroots-submodules
    eglot-trx-ignores-subroots-scan)
  "Functions finding the subroots of a project.
Each is called with the project and returns a list of directory names;
the results are merged.  Used by the default method of
`eglot-trx-ignores-subroots'.")

(defvar eglot-trx-ignores--dir-locals nil
  "Dir-local variables of the project being resolved: an alist.")

(defun eglot-trx-ignores--read-dir-locals (root)
  "Return the alist of dir-local variables for directory ROOT."
  (with-temp-buffer
    (setq default-directory root)
    (let ((enable-local-variables :all))
      (hack-dir-local-variables))
    file-local-variables-alist))

(defun eglot-trx-ignores--setting (var)
  "Return VAR's value in the project being resolved.
That is its dir-local value, if it has a valid one, else its global
value."
  (let ((probe (assq var eglot-trx-ignores--dir-locals))
        (safe (get var 'safe-local-variable)))
    (if (and probe (or (null safe) (funcall safe (cdr probe))))
        (cdr probe)
      (default-value var))))

(defun eglot-trx-ignores--root (project)
  "Return the root of PROJECT as an absolute directory name."
  (file-name-as-directory (expand-file-name (project-root project))))

(defun eglot-trx-ignores-subroots-root (project)
  "Return the root of PROJECT, as a subroot."
  (list (eglot-trx-ignores--root project)))

(defun eglot-trx-ignores-subroots-explicit (project)
  "Return the directories of PROJECT in `eglot-trx-ignores-subroots'."
  (let ((default-directory (eglot-trx-ignores--root project)))
    (cl-loop for glob in (eglot-trx-ignores--setting 'eglot-trx-ignores-subroots)
             append (cl-loop for f in (file-expand-wildcards
                                       (directory-file-name glob) t)
                             when (file-directory-p f)
                             collect (file-name-as-directory f)))))

(defun eglot-trx-ignores-subroots-submodules (project)
  "Return the Git submodules of PROJECT, read from its .gitmodules."
  (let ((root (eglot-trx-ignores--root project)))
    (with-temp-buffer
      (when (ignore-errors
              (insert-file-contents (expand-file-name ".gitmodules" root)))
        (cl-loop while (re-search-forward "^[ \t]*path *= *\\(.+?\\)[ \t]*$"
                                          nil t)
                 for dir = (expand-file-name (match-string 1) root)
                 when (file-directory-p dir)
                 collect (file-name-as-directory dir))))))

(cl-defgeneric eglot-trx-ignores-subroots (project)
  "Return the subroots of PROJECT: directories to evaluate the rules in.
A list of absolute directory names, including the project root.  The
default method merges the results of
`eglot-trx-ignores-subroot-functions'; a custom project backend that
knows its parts can specialize it, e.g.

  (cl-defmethod eglot-trx-ignores-subroots ((p (head my-workspace)))
    (cons (project-root p) (my-workspace-repositories p)))")

(cl-defmethod eglot-trx-ignores-subroots (project)
  "Merge the subroots found by `eglot-trx-ignores-subroot-functions' for PROJECT."
  (let (dirs)
    (dolist (fn eglot-trx-ignores-subroot-functions)
      (dolist (d (funcall fn project))
        (cl-pushnew (file-name-as-directory (expand-file-name d)) dirs
                    :test #'equal)))
    (nreverse dirs)))

;;;; Patterns

(defun eglot-trx-ignores--glob-regexp (glob)
  "Convert GLOB to a regexp matching file names relative to some directory.
\"**\" matches any characters, \"*\" and \"?\" any but /, and [...]
character classes are kept."
  (let ((i 0) (n (length glob)) (out nil))
    (while (< i n)
      (let ((c (aref glob i)))
        (cond
         ((and (eq c ?*) (< (1+ i) n) (eq (aref glob (1+ i)) ?*))
          ;; "**/" also matches no directory at all.
          (if (and (< (+ i 2) n) (eq (aref glob (+ i 2)) ?/))
              (progn (push "\\(?:.*/\\)?" out) (cl-incf i 3))
            (push ".*" out) (cl-incf i 2)))
         ((eq c ?*) (push "[^/]*" out) (cl-incf i))
         ((eq c ??) (push "[^/]" out) (cl-incf i))
         ((and (eq c ?\[) (string-match "\\[\\(!\\|\\^\\)?\\([^]]+\\)\\]"
                                        glob i)
               (= (match-beginning 0) i))
          (push (concat "[" (and (match-beginning 1) "^")
                        (match-string 2 glob) "]")
                out)
          (setq i (match-end 0)))
         (t (push (regexp-quote (string c)) out) (cl-incf i)))))
    (apply #'concat (nreverse out))))

(defun eglot-trx-ignores--entry (pattern base)
  "Parse PATTERN, relative to directory BASE, into an entry.
An entry is (ANCHOR . GLOB): ANCHOR is the absolute directory GLOB is
relative to, or nil for a pattern matching anywhere."
  (if (string-prefix-p "./" pattern)
      (cons base (substring pattern 2))
    (cons nil pattern)))

(defun eglot-trx-ignores--entry-key (entry)
  "Return a key identifying what ENTRY ignores, whatever its anchor.
The absolute pattern for an anchored entry, the pattern otherwise."
  (if (car entry) (concat (car entry) (cdr entry)) (cdr entry)))

(defun eglot-trx-ignores--entry-regexp (entry)
  "Return a regexp matching absolute file names that ENTRY ignores.
Directory names must end in a slash to be matched by patterns that
only match directories."
  (pcase-let* ((`(,anchor . ,glob) entry)
               (dir-only (string-suffix-p "/" glob))
               (core (eglot-trx-ignores--glob-regexp
                      (string-trim-right glob "/+"))))
    (concat (if anchor
                (concat "\\`" (regexp-quote anchor))
              "/")
            core
            (if dir-only "/" "\\(?:/\\|\\'\\)"))))

(defun eglot-trx-ignores--compile (entries)
  "Return a regexp matching the file names ignored by ENTRIES, or nil."
  (when entries
    (mapconcat (lambda (e) (concat "\\(?:" (eglot-trx-ignores--entry-regexp e)
                                   "\\)"))
               entries "\\|")))

(defun eglot-trx-ignores--marker-matches-p (marker dir names)
  "Non-nil if MARKER of a rule matches directory DIR, containing NAMES."
  (cond ((eq marker t) t)
        ((stringp marker)
         (if (string-match-p "[*?[]" marker)
             (let ((re (wildcard-to-regexp marker)))
               (cl-some (lambda (n) (string-match-p re n)) names))
           (member marker names)))
        ((functionp marker) (funcall marker dir))
        ((consp marker)
         (cl-some (lambda (m) (eglot-trx-ignores--marker-matches-p m dir names))
                  marker))))

(defun eglot-trx-ignores--rules ()
  "Return all the rules: the defaults, then the user's."
  (append eglot-trx-ignores-default-rules eglot-trx-ignores-rules))

(defun eglot-trx-ignores--rule-patterns (rule dir)
  "Return the pattern strings of RULE applied to directory DIR."
  (let ((pats (cdr rule)))
    (cl-loop for p in (if (functionp pats) (list pats) pats)
             append (cond ((stringp p) (list p))
                          ((functionp p)
                           (condition-case err
                               (cl-remove-if-not #'stringp (funcall p dir))
                             (error
                              (display-warning
                               'eglot-trx
                               (format "Ignore rule for %S failed in %s: %s"
                                       (car rule) dir
                                       (error-message-string err)))
                              nil)))))))

(defvar eglot-trx-ignores--listings nil
  "Listings of the directories read while computing ignores, or nil.
A hash table mapping directory names to their
`eglot-trx-ignores--listing', so each is read once.")

(defun eglot-trx-ignores--listing (dir)
  "Return the files of DIR: (NAMES . SUBDIRS), or nil if it can't be read.
NAMES are the names of all its files, including \".\" and \"..\",
SUBDIRS those of its directories (and symbolic links to directories),
in the same order.  Directories are told apart without a `stat' of
each file where possible: `file-name-all-completions' marks them."
  (let ((known (if eglot-trx-ignores--listings
                   (gethash dir eglot-trx-ignores--listings 'unknown)
                 'unknown)))
    (if (not (eq known 'unknown))
        known
      (let ((listing
             (ignore-errors
               (let ((completion-regexp-list nil)
                     names subdirs)
                 (dolist (f (file-name-all-completions "" dir))
                   (if (string-suffix-p "/" f)
                       (let ((n (substring f 0 -1)))
                         (push n names)
                         (push n subdirs))
                     (push f names)))
                 (cons (nreverse names) (nreverse subdirs))))))
        (when eglot-trx-ignores--listings
          (puthash dir listing eglot-trx-ignores--listings))
        listing))))

(defun eglot-trx-ignores--dir-names (dir)
  "Return the file names in DIR, or nil if it cannot be read."
  (car (eglot-trx-ignores--listing dir)))

(defun eglot-trx-ignores--vc-backend (names)
  "Return the VC backend whose repository marker is among NAMES, or nil."
  (cl-loop for (backend . marker) in project-vc-backend-markers-alist
           when (and (memq backend vc-handled-backends) (member marker names))
           return backend))

(defun eglot-trx-ignores--subroot-p (dir names)
  "Non-nil if directory DIR, containing NAMES, is a subroot.
That is if it holds a repository or a marker of a rule other than t."
  (or (eglot-trx-ignores--vc-backend names)
      (cl-some (lambda (rule)
                 (and (not (eq (car rule) t))
                      (eglot-trx-ignores--marker-matches-p (car rule) dir
                                                           names)))
               (eglot-trx-ignores--rules))))

(defun eglot-trx-ignores--subroot-entries (dir names)
  "Return the entries and negations of the rules applying to DIR.
NAMES are the files in DIR.  Return (ENTRIES NEGATIONS FIRED), FIRED
being the markers of the rules that applied."
  (let (entries negations fired)
    (dolist (rule (eglot-trx-ignores--rules))
      (when (eglot-trx-ignores--marker-matches-p (car rule) dir names)
        (push (car rule) fired)
        (dolist (p (eglot-trx-ignores--rule-patterns rule dir))
          (if (string-prefix-p "!" p)
              (push (eglot-trx-ignores--entry (substring p 1) dir) negations)
            (push (eglot-trx-ignores--entry p dir) entries)))))
    (list (nreverse entries) (nreverse negations) (nreverse fired))))

(defun eglot-trx-ignores--vc-entries (dir backend)
  "Return entries for the ignore file of the BACKEND repository at DIR."
  (require 'vc)
  (cl-loop for line in (ignore-errors
                         (vc-call-backend backend 'ignore-completion-table dir))
           for entry = (string-trim line)
           unless (or (string-empty-p entry)
                      (memq (aref entry 0) '(?# ?!)))
           collect (if (string-match "/." entry)
                       ;; A slash at the start or in the middle roots
                       ;; the pattern (as in project.el).
                       (cons dir (string-remove-prefix "/" entry))
                     (cons nil entry))))

;;;; Scanning

(defun eglot-trx-ignores-subroots-scan (project)
  "Return subroots of PROJECT found by a bounded scan for markers.
See `eglot-trx-ignores-scan-depth'.  Directories ignored by the
subroots found above them are not entered, nor are those whose name
starts with a dot.  In remote projects, the scan is limited by
`eglot-trx-ignores-remote-scan-depth'."
  (let* ((root (eglot-trx-ignores--root project))
         (depth (eglot-trx-ignores--setting 'eglot-trx-ignores-scan-depth))
         (depth (if (and (natnump depth)
                         (natnump eglot-trx-ignores-remote-scan-depth)
                         (file-remote-p root))
                    (min depth eglot-trx-ignores-remote-scan-depth)
                  depth))
         (extra (eglot-trx-ignores--extra-entries root))
         (found nil)
         ;; Items: (DIR LEVEL ENTRIES), ENTRIES those of the subroots
         ;; above DIR.
         (queue (list (list root 0 extra))))
    (when (and (natnump depth) (> depth 0))
      (while queue
        (pcase-let* ((`(,dir ,level ,inherited) (pop queue))
                     (`(,names . ,subdirs) (eglot-trx-ignores--listing dir))
                     (entries inherited))
          (when (or (equal dir root) (eglot-trx-ignores--subroot-p dir names))
            (unless (equal dir root) (push dir found))
            (setq entries (append (car (eglot-trx-ignores--subroot-entries
                                        dir names))
                                  inherited)))
          (when (< level depth)
            (let ((re (eglot-trx-ignores--compile entries)))
              (dolist (n subdirs)
                (unless (or (string-prefix-p "." n)
                            (member n vc-directory-exclusion-list))
                  (let ((child (concat dir n "/")))
                    (unless (and re (string-match-p re child))
                      (setq queue (nconc queue (list (list child (1+ level)
                                                           entries)))))))))))))
    (nreverse found)))

;;;; Resolution

(cl-defstruct (eglot-trx-ignores--resolution
               (:constructor eglot-trx-ignores--make-resolution)
               (:copier nil))
  "The ignores computed for a project."
  root subroots entries regexp time rules)

(defvar eglot-trx-ignores--cache (make-hash-table :test #'equal)
  "Map project roots to their `eglot-trx-ignores--resolution'.")

(defvar eglot-trx-ignores--recompute-timers (make-hash-table :test #'equal)
  "Map project roots to the idle timer computing their ignores again.")

(defvar eglot-trx-ignores--synchronous nil
  "Non-nil to compute expired ignores again at once, not when idle.
For tests.")

(defun eglot-trx-ignores--cancel-recomputes ()
  "Cancel the pending recomputations of ignores."
  (maphash (lambda (_ timer) (cancel-timer timer))
           eglot-trx-ignores--recompute-timers)
  (clrhash eglot-trx-ignores--recompute-timers))

(defun eglot-trx-ignores--clear-cache ()
  "Forget the computed ignores of all projects."
  (eglot-trx-ignores--cancel-recomputes)
  (clrhash eglot-trx-ignores--cache))

(defun eglot-trx-ignores--extra-entries (root)
  "Return the entries of the project's own patterns, relative to ROOT.
From `eglot-trx-ignores-extra' (without negations) and
`project-vc-ignores'."
  (cl-loop for p in (append (eglot-trx-ignores--setting 'eglot-trx-ignores-extra)
                            (eglot-trx-ignores--setting 'project-vc-ignores))
           unless (string-prefix-p "!" p)
           collect (eglot-trx-ignores--entry p root)))

(defvar eglot-trx-ignores--resolving nil
  "Non-nil while ignores are being computed, to prevent recursion.")

(defun eglot-trx-ignores--compute (project)
  "Compute the `eglot-trx-ignores--resolution' of PROJECT."
  (let* ((root (eglot-trx-ignores--root project))
         (eglot-trx-ignores--dir-locals
          (eglot-trx-ignores--read-dir-locals root))
         (eglot-trx-ignores--resolving t)
         (eglot-trx-ignores--listings (make-hash-table :test #'equal))
         (subroots nil)
         (entries (eglot-trx-ignores--extra-entries root))
         (negations
          (cl-loop for p in (eglot-trx-ignores--setting 'eglot-trx-ignores-extra)
                   when (string-prefix-p "!" p)
                   collect (eglot-trx-ignores--entry (substring p 1) root))))
    (dolist (dir (eglot-trx-ignores-subroots project))
      (let* ((names (eglot-trx-ignores--dir-names dir))
             (backend (and (not (equal dir root))
                           (eglot-trx-ignores--vc-backend names)))
             (rules (eglot-trx-ignores--subroot-entries dir names))
             (vc (and backend (eglot-trx-ignores--vc-entries dir backend))))
        (push (list :dir dir :backend backend :markers (nth 2 rules)
                    :entries (append (car rules) vc))
              subroots)
        (setq entries (append entries (car rules) vc)
              negations (append negations (nth 1 rules)))))
    (setq entries (cl-remove-duplicates
                   (cl-set-difference entries negations
                                      :test #'equal
                                      :key #'eglot-trx-ignores--entry-key)
                   :test #'equal :key #'eglot-trx-ignores--entry-key
                   :from-end t))
    (eglot-trx-ignores--make-resolution
     :root root :subroots (nreverse subroots) :entries entries
     ;; The matcher also knows the root repository's own ignores,
     ;; which project.el applies itself when listing files.
     :regexp (eglot-trx-ignores--compile
              (append entries
                      (when-let* ((backend (eglot-trx-ignores--vc-backend
                                            (eglot-trx-ignores--dir-names root))))
                        (eglot-trx-ignores--vc-entries root backend))))
     :time (float-time) :rules (eglot-trx-ignores--rules))))

(defvar eglot-trx-ignores-refresh-hook nil
  "Hook run when computed ignores may have changed.
That is by `eglot-trx-ignores-refresh', after forgetting the ignores,
and when ignores computed again after `eglot-trx-ignores-cache-timeout'
differ from those used until then.")

(defun eglot-trx-ignores--expired-p (resolution)
  "Non-nil if RESOLUTION is older than the cache timeout of its project."
  (>= (- (float-time) (eglot-trx-ignores--resolution-time resolution))
      (if (file-remote-p (eglot-trx-ignores--resolution-root resolution))
          eglot-trx-ignores-remote-cache-timeout
        eglot-trx-ignores-cache-timeout)))

(defun eglot-trx-ignores--recompute (project &optional cache)
  "Compute the ignores of PROJECT again, in CACHE.
CACHE defaults to `eglot-trx-ignores--cache'.  Run
`eglot-trx-ignores-refresh-hook' if they changed.  Return the new
resolution."
  (let* ((cache (or cache eglot-trx-ignores--cache))
         (root (eglot-trx-ignores--root project))
         (old (gethash root cache))
         (new (puthash root (eglot-trx-ignores--compute project) cache)))
    (when (and old
               (not (and (equal (eglot-trx-ignores--resolution-entries old)
                                (eglot-trx-ignores--resolution-entries new))
                         (equal (eglot-trx-ignores--resolution-regexp old)
                                (eglot-trx-ignores--resolution-regexp new)))))
      (run-hooks 'eglot-trx-ignores-refresh-hook))
    new))

(defun eglot-trx-ignores--schedule-recompute (project)
  "Compute the ignores of PROJECT again when Emacs is idle.
Unless that is already pending.  Nothing is done if the cache was
emptied meanwhile."
  (let ((root (eglot-trx-ignores--root project))
        (cache eglot-trx-ignores--cache)
        (timers eglot-trx-ignores--recompute-timers))
    (unless (gethash root timers)
      (puthash
       root
       (run-with-idle-timer
        eglot-trx-ignores-recompute-delay nil
        (lambda ()
          (remhash root timers)
          (when (gethash root cache)
            (with-demoted-errors "eglot-trx ignores: %S"
              (eglot-trx-ignores--recompute project cache)))))
       timers))))

(defun eglot-trx-ignores-resolve (project)
  "Return the computed ignores of PROJECT, from the cache if possible.
They are computed if not cached, or if the rules changed.  After
`eglot-trx-ignores-cache-timeout', the cached ignores are still
returned, and computed again when Emacs is idle."
  (let* ((root (eglot-trx-ignores--root project))
         (cached (gethash root eglot-trx-ignores--cache)))
    (cond ((not (and cached
                     (equal (eglot-trx-ignores--resolution-rules cached)
                            (eglot-trx-ignores--rules))))
           (puthash root (eglot-trx-ignores--compute project)
                    eglot-trx-ignores--cache))
          ((not (eglot-trx-ignores--expired-p cached)) cached)
          (eglot-trx-ignores--synchronous
           (eglot-trx-ignores--recompute project))
          (t (eglot-trx-ignores--schedule-recompute project)
             cached))))

(defun eglot-trx-ignores-entries (project)
  "Return the ignore entries of PROJECT.
A list of (ANCHOR . GLOB): GLOB is relative to the absolute directory
ANCHOR, or matches anywhere if ANCHOR is nil.  A GLOB ending in / only
matches directories."
  (eglot-trx-ignores--resolution-entries (eglot-trx-ignores-resolve project)))

(defun eglot-trx-ignores-for (project &optional dir)
  "Return the ignore patterns of PROJECT relative to directory DIR.
DIR defaults to the project root.  The patterns are in the format of
`project-ignores': patterns anchored in DIR start with \"./\", those
anchored outside DIR are left out."
  (let ((dir (file-name-as-directory
              (expand-file-name (or dir (project-root project))))))
    (delete-dups
     (cl-loop for (anchor . glob) in (eglot-trx-ignores-entries project)
              for full = (and anchor (concat anchor glob))
              if (null anchor) collect glob
              else if (string-prefix-p dir full)
              collect (concat "./" (substring full (length dir)))))))

(defun eglot-trx-ignores-ignored-p (project file)
  "Non-nil if FILE is ignored in PROJECT.
FILE is an absolute file name; directory names must end in a slash
for patterns matching only directories to apply.  Besides
`eglot-trx-ignores-entries', the ignore file of the repository at the
project root (.gitignore...) is used."
  (when-let* ((re (eglot-trx-ignores--resolution-regexp
                   (eglot-trx-ignores-resolve project))))
    (string-match-p re (expand-file-name file))))

;;;###autoload
(defun eglot-trx-ignores-refresh ()
  "Forget the computed ignores of all projects, to compute them again.
Use it after adding a repository or a marker file, sooner than
`eglot-trx-ignores-cache-timeout', or changing .dir-locals.el (whose
variables project.el also caches).  Language servers are sent their
updated settings; their file watches are only updated by reconnecting
\(\\[eglot-reconnect])."
  (interactive)
  (eglot-trx-ignores--clear-cache)
  ;; project.el keeps the dir-local variables it read (including
  ;; `project-vc-ignores') until its cache is cleared.
  (when (fboundp 'project--clear-cache)
    (project--clear-cache))
  (run-hooks 'eglot-trx-ignores-refresh-hook)
  (when (called-interactively-p 'interactive)
    (message "eglot-trx: ignores will be computed again")))

;;;###autoload
(defun eglot-trx-ignores-describe (&optional project)
  "Describe the ignores of PROJECT, by default the current project."
  (interactive)
  (let* ((project (or project (project-current t)))
         (eglot-trx-ignores--cache (make-hash-table :test #'equal))
         (res (eglot-trx-ignores-resolve project))
         (root (eglot-trx-ignores--resolution-root res)))
    (with-help-window "*eglot-trx ignores*"
      (princ (format "Project: %s\nMode `eglot-trx-ignores-mode': %s\n\n"
                     root (if (bound-and-true-p eglot-trx-ignores-mode)
                              "on" "off")))
      (princ "Subroots:\n")
      (dolist (s (eglot-trx-ignores--resolution-subroots res))
        (princ (format "  %s%s\n"
                       (let ((rel (file-relative-name (plist-get s :dir) root)))
                         (if (equal rel "./") "./ (root)" rel))
                       (if-let* ((b (plist-get s :backend)))
                           (format "  [%s repository]" b)
                         "")))
        (dolist (m (plist-get s :markers))
          (princ (format "      rule %S\n" m))))
      (princ "\nIgnored, relative to the root:\n")
      (dolist (p (eglot-trx-ignores-for project root))
        (princ (format "  %s\n" p)))
      (let ((outside (cl-loop for (anchor . glob)
                              in (eglot-trx-ignores--resolution-entries res)
                              when (and anchor (not (string-prefix-p root anchor)))
                              collect (concat anchor glob))))
        (when outside
          (princ "\nIgnored, outside the root:\n")
          (dolist (p outside) (princ (format "  %s\n" p))))))))

;;;; project.el integration

;; The VC backend's `project-files' (the common case, and what Eglot
;; uses to choose the directories it watches) does not call
;; `project-ignores': it reads `project-vc-ignores' with the internal
;; `project--value-in-dir', which returns its dir-local value if set,
;; else its global value, and passes it to "git ls-files" or "hg
;; files" as exclusions (or to find, for a directory not under version
;; control).  So the ignores are added by advising
;; `project--value-in-dir', while a VC project's files are listed.
;; Git takes the patterns relative to the top of the work tree
;; (":(exclude,glob,top)"), the others relative to the listed
;; directory.
;;
;; For everything else (xref's searches, project backends using the
;; default `project-files'), an `:around' method of `project-ignores'
;; adds the ignores relative to the directory asked about.

(defvar eglot-trx-ignores--listing nil
  "The VC project whose files `project-files' is listing, or nil.")

(defun eglot-trx-ignores--listing-anchor (project dir)
  "Return the directory patterns are relative to when listing DIR of PROJECT."
  (require 'vc)
  (let* ((dir (file-name-as-directory (expand-file-name dir)))
         (backend (if (equal dir (eglot-trx-ignores--root project))
                      (nth 1 project)
                    (vc-responsible-backend dir t))))
    (or (and (eq backend 'Git)
             (when-let* ((top (ignore-errors (vc-call-backend 'Git 'root dir))))
               (file-name-as-directory (expand-file-name top))))
        dir)))

(defun eglot-trx-ignores--value-in-dir-advice (orig var dir &rest args)
  "Around advice for `project--value-in-dir'.
Call ORIG with VAR, DIR and ARGS.  When VAR is `project-vc-ignores'
and a VC project's files are being listed, add the project's ignores."
  (let ((value (apply orig var dir args)))
    (if (and (eq var 'project-vc-ignores)
             eglot-trx-ignores--listing
             (not eglot-trx-ignores--resolving))
        (let ((project eglot-trx-ignores--listing)
              (eglot-trx-ignores--listing nil))
          (delete-dups
           (append value
                   (eglot-trx-ignores-for
                    project
                    (eglot-trx-ignores--listing-anchor project dir)))))
      value)))

(cl-defmethod project-files :around ((project (head vc)) &optional _dirs)
  "List PROJECT's files without the ignores of `eglot-trx-ignores-mode'."
  (if (and (bound-and-true-p eglot-trx-ignores-mode)
           (not eglot-trx-ignores--resolving))
      (let ((eglot-trx-ignores--listing project))
        (cl-call-next-method))
    (cl-call-next-method)))

(cl-defmethod project-ignores :around (project dir)
  "Add the ignores of `eglot-trx-ignores-mode' for PROJECT in DIR."
  (let ((value (cl-call-next-method)))
    (if (and project dir
             (bound-and-true-p eglot-trx-ignores-mode)
             (not eglot-trx-ignores--resolving))
        (delete-dups (append value (eglot-trx-ignores-for project dir)))
      value)))

;;;###autoload
(define-minor-mode eglot-trx-ignores-mode
  "Make project.el skip the directories ignored by eglot-trx.
`project-files' (used by `project-find-file', `project-find-regexp',
Eglot's file watches...) and `project-ignores' (used by xref's
searches) leave out the directories the rules of
`eglot-trx-ignores-rules' give for the languages found in the project.
\\[eglot-trx-ignores-describe] shows them."
  :global t
  :group 'eglot-trx-ignores
  (if eglot-trx-ignores-mode
      (advice-add 'project--value-in-dir :around
                  #'eglot-trx-ignores--value-in-dir-advice)
    (advice-remove 'project--value-in-dir
                   #'eglot-trx-ignores--value-in-dir-advice))
  (eglot-trx-ignores--clear-cache))

(provide 'eglot-trx-ignores)
;;; eglot-trx-ignores.el ends here
