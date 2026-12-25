;;; eglot-trx-sandbox-profile.el --- Confine programs by profile  -*- lexical-binding: t; -*-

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

;; `eglot-trx-sandbox-wrap' returns the command that runs a program
;; confined as a profile says.  A profile says what the program may do,
;; not how that is enforced: which files it can read and write, how it
;; can use the network, what it finds in its environment, and its
;; capabilities, such as creating processes.  A backend, chosen by
;; `eglot-trx-sandbox-backend', translates this: to options of bubblewrap
;; and a filter of system calls (see eglot-trx-seccomp.el), or to rules
;; for sandbox-exec.
;;
;; Backends differ in what they can do; `eglot-trx-sandbox--support'
;; knows how each fares with every setting.  A program does not start if
;; a capability that it needs cannot be granted.  If a restriction is not
;; enforced, there is a warning, or an error if the profile is strict.
;; M-x eglot-trx-sandbox-describe-profile shows all of it.
;;
;; `eglot-trx-sandbox-define-profile' defines a profile, possibly based
;; on another; users can change profiles and add their own in
;; `eglot-trx-sandbox-profiles'.  There are:
;;
;; - `html-parser', for the process of eglot-trx-sandbox.el, which can do
;;   nothing but compute, and read Emacs's installation and its input.
;; - `language-server', to base profiles for language servers on.  It can
;;   read the project and the server, and write temporary files.  The
;;   profiles based on it are in eglot-trx-sandbox-eglot.el.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'eglot-trx)
(require 'eglot-trx-seccomp)

(defgroup eglot-trx-sandbox nil
  "Running programs, and parsing untrusted data, in a sandbox."
  :group 'eglot-trx
  :prefix "eglot-trx-sandbox-")

(defcustom eglot-trx-sandbox-backend 'auto
  "How processes, such as the one parsing web pages, are confined.
`bwrap' uses bubblewrap (Linux), `sandbox-exec' the program of that
name (macOS); if the program is missing, the process does not start.  `none'
runs it unconfined.  `auto' is `bwrap' on GNU/Linux, `sandbox-exec'
on macOS, and on Windows `none', with a warning; on other systems
processes do not start, and `none' must be chosen explicitly."
  :type '(choice (const :tag "By operating system" auto)
                 (const :tag "bubblewrap" bwrap)
                 (const :tag "sandbox-exec" sandbox-exec)
                 (const :tag "No sandbox" none))
  :risky t)

(defcustom eglot-trx-sandbox-extra-paths nil
  "More files and directories that a sandboxed Emacs may read.
System libraries and Emacs's installation are found automatically; add
to these if Emacs needs libraries in unusual places to start."
  :type '(repeat file)
  :risky t)

;;;; Profiles

(defcustom eglot-trx-sandbox-home-directory
  (locate-user-emacs-file "eglot-trx/sandbox-homes/")
  "Where the private home directories of sandboxed programs are.
See :home in `eglot-trx-sandbox-define-profile'."
  :type 'directory
  :risky t)

(defconst eglot-trx-sandbox--properties
  '(:inherit :base :capabilities :network :project :read :write :home :tmp
    :environment :memory :strict :accept :bwrap :seatbelt)
  "The properties of profiles.")

(defconst eglot-trx-sandbox--accumulated
  '(:capabilities :read :write :environment :accept
    ;; In :bwrap and :seatbelt.
    :allow :options :rules)
  "The properties that add to those inherited instead of replacing them.")

(defconst eglot-trx-sandbox--nested
  '((:bwrap :system-calls :allow :options)
    (:seatbelt :rules))
  "The properties that are plists, with the properties in those.")

(defconst eglot-trx-sandbox-capabilities
  '((subprocesses "Create processes, and run other programs in them.")
    (jit "Generate machine code and run it, as just-in-time compilers do.")
    (debug "Inspect and control other processes of the sandbox.")
    (nested-sandbox "Confine subprocesses further, by a sandbox of its own."))
  "What :capabilities in profiles can have: (NAME DESCRIPTION).")

(defconst eglot-trx-sandbox--limits
  '(hidden-files network subprocesses jit debug nested-sandbox memory
    system-calls)
  "What :accept in profiles can have.")

(defvar eglot-trx-sandbox--defined nil
  "Alist of the profiles defined by `eglot-trx-sandbox-define-profile'.")

(defcustom eglot-trx-sandbox-profiles nil
  "Changes to sandbox profiles, and more profiles: an alist (NAME . PLIST).
If there is a profile NAME, the properties in PLIST change it, in the
way that they change an inherited profile.  They are described in
`eglot-trx-sandbox-define-profile'.  For instance, this lets language
servers debug processes and read a directory:

  ((language-server :capabilities (debug) :read (\"~/.local/lib\")))

`eglot-trx-sandbox-describe-profile' shows the result."
  :type '(alist :key-type symbol :value-type plist)
  :risky t)

(defun eglot-trx-sandbox-define-profile (name &rest properties)
  "Define the sandbox profile NAME, a symbol, with PROPERTIES:

:inherit PROFILE -- Start from the properties of PROFILE.
:base BASE -- `minimal', for programs that only compute, or `general',
  for others.  This is about details of the system that profiles do not
  deal with.  It must be there, or inherited.
:capabilities CAPABILITIES -- What the program may do, a list of names in
  `eglot-trx-sandbox-capabilities'.
:network ACCESS -- nil for none; `loopback' to connect to itself through
  a loopback interface; `outbound' to connect to anything, this machine
  included, but not accept connections; `full' for all; `relay' for none
  but a connection to one Unix socket, given by :socket when the program
  is run.  Who listens there decides what can be reached through it:
  see eglot-trx-download.el.
:project ACCESS -- `read' or `write', the access to the project that the
  program is run for, or nil for none.  With `write', the version
  control data in .git can still only be read, and so can directories
  outside of the project's that belong to it (see `project-external-roots').
:read PATHS -- Files and directories to read.  Those that do not exist
  are ignored.  See below for what else than file names there can be.
:write PATHS -- Files and directories to read and write.
:home NAME -- A string: have a home directory of its own, in the directory
  NAME of `eglot-trx-sandbox-home-directory', one for each project.  It
  is created if needed, and kept, for caches and the like.  Paths in the
  real home directory given by :read and :write are still accessible,
  and are in it, too, by the same names relative to it.
:tmp BOOLEAN -- Whether there is a private directory for temporary files.
:environment VARIABLES -- Names of the environment variables to keep, or
  strings NAME=VALUE; the last one for a variable counts.  In VALUE,
  \"{home}\" is the directory of :home, by a name that is valid outside
  of the sandbox, too.  (offline VARIABLE...) are only for programs
  without access to the network outside of this machine.  (default NAME
  FILE) keeps NAME, or else sets it to FILE, expanded outside of the
  sandbox: for programs that find files in the home directory, which
  :home changes.
:memory BYTES -- Limit of each process's address space, or nil.
:strict BOOLEAN -- Whether not to run if a restriction is not enforced.
:accept LIMITS -- Restrictions that need not be enforced: neither
  :strict nor warnings apply to them.  They have the names that
  `eglot-trx-sandbox-describe-profile' shows.

The following are for what the above cannot express:

:bwrap PLIST -- For bubblewrap: :system-calls, a policy as in
  `eglot-trx-seccomp-filter' to replace that of BASE, or `unfiltered';
  :allow, a list of system calls to allow, as groups in
  `eglot-trx-seccomp-groups' or rules; and :options, a list of strings.
:seatbelt PLIST -- For sandbox-exec: :rules, a list of strings.

Properties with lists of things add to those inherited; others replace
them.

Besides file names, PATHS can have:

`libraries' -- The system's libraries.
`system' -- Those, the system's programs, and what they read in /etc.
`emacs' -- The installation of this Emacs.
`program' -- The program run, with the files its arguments name.
\(program NAME) -- The program NAME, as found in variable `exec-path'.
\(env VARIABLE DEFAULT FILE...) -- The value of the environment VARIABLE,
  or else DEFAULT, which may be nil; or just the FILEs in it.
\(project FILE) -- FILE in the project, unless it leads out of it.
\(option NAME) -- The argument that follows NAME in the command run.
\(call FUNCTION) -- The file names that FUNCTION returns, given the
  project's directory, or nil if there is none.

For :write, `project' and `option' create missing directories."
  (declare (indent 1))
  (setf (alist-get name eglot-trx-sandbox--defined) properties))

(defun eglot-trx-sandbox--merge (base properties &optional allowed)
  "Return the plist BASE changed by the plist PROPERTIES.
ALLOWED are the properties there can be, by default those of profiles."
  (setq base (copy-sequence base))
  (cl-loop for (key value) on properties by #'cddr
           for old = (plist-get base key)
           for nested = (alist-get key eglot-trx-sandbox--nested)
           do (unless (memq key (or allowed eglot-trx-sandbox--properties))
                (error "Unknown sandbox profile property: %S" key))
           (setq base (plist-put
                       base key
                       (cond
                        (nested (eglot-trx-sandbox--merge old value nested))
                        ((memq key eglot-trx-sandbox--accumulated)
                         (append old value))
                        (t value)))))
  base)

(defun eglot-trx-sandbox--check (name profile)
  "Signal an error if PROFILE, the properties of NAME, are invalid."
  (cl-flet ((check (key valid)
              (unless valid
                (error "Sandbox profile `%s' has an invalid %s: %S"
                       name key (plist-get profile key)))))
    (check :base (memq (plist-get profile :base) '(minimal general)))
    (check :network (memq (plist-get profile :network)
                          '(nil loopback outbound full relay)))
    (check :project (memq (plist-get profile :project) '(nil read write)))
    (check :capabilities (cl-every (lambda (capability)
                                     (assq capability
                                           eglot-trx-sandbox-capabilities))
                                   (plist-get profile :capabilities)))
    (check :accept (cl-subsetp (plist-get profile :accept)
                               eglot-trx-sandbox--limits))
    ;; It names a directory, and must not lead out of its parent.
    (check :home (let ((home (plist-get profile :home)))
                   (or (null home)
                       (and (stringp home)
                            (string-match-p "\\`[[:alnum:]_][[:alnum:]_.-]*\\'"
                                            home)))))))

(defun eglot-trx-sandbox-profile (name &optional heirs)
  "Return the properties of the sandbox profile NAME, a plist.
They include those inherited and those in `eglot-trx-sandbox-profiles'.
HEIRS are the profiles inheriting from it, to detect cycles."
  (when (memq name heirs)
    (error "Sandbox profile `%s' inherits from itself" name))
  (let* ((defined (assq name eglot-trx-sandbox--defined))
         (custom (assq name eglot-trx-sandbox-profiles))
         (own (if (or defined custom)
                  (eglot-trx-sandbox--merge
                   (eglot-trx-sandbox--merge nil (cdr defined)) (cdr custom))
                (error "No sandbox profile `%s'" name)))
         (parent (plist-get own :inherit))
         (profile (eglot-trx-sandbox--merge
                   (and parent
                        (eglot-trx-sandbox-profile parent (cons name heirs)))
                   own)))
    (unless heirs
      (eglot-trx-sandbox--check name profile))
    profile))

(eglot-trx-sandbox-define-profile 'html-parser
  :base 'minimal
  :read '(libraries emacs)
  :environment '("LANG=C.UTF-8")
  :memory (* 2 1024 1024 1024)
  ;; Not enforced on macOS.  Without files to write, processes and the
  ;; network, there is little to gain from them.
  :accept '(hidden-files jit memory))

(eglot-trx-sandbox-define-profile 'language-server
  :base 'general
  ;; They propose changes, but Emacs makes them.
  :project 'read
  :read '(system program)
  :tmp t
  :environment '("HOME" "PATH" "LANG" "LC_ALL" "LC_CTYPE" "USER" "LOGNAME" "TZ")
  ;; The latter is not enforced on macOS.
  :accept '(hidden-files jit))

(defun eglot-trx-sandbox--can-p (profile capability)
  "Return non-nil if PROFILE, a plist, has CAPABILITY."
  (memq capability (plist-get profile :capabilities)))

;;;; Backends

(defvar eglot-trx-sandbox--warned nil
  "Non-nil once the user was warned that there is no sandbox.")

(defun eglot-trx-sandbox--backend ()
  "Return the backend to use: `bwrap', `sandbox-exec' or `none'.
Signal an error if `eglot-trx-sandbox-backend' is `auto' and there is
none for this system."
  (if (not (eq eglot-trx-sandbox-backend 'auto))
      eglot-trx-sandbox-backend
    (pcase system-type
      ('gnu/linux 'bwrap)
      ('darwin 'sandbox-exec)
      ((or 'windows-nt 'cygwin 'ms-dos)
       (unless eglot-trx-sandbox--warned
         (setq eglot-trx-sandbox--warned t)
         (display-warning
          'eglot-trx
          (concat "There is no sandbox for Windows: programs"
                  " processing untrusted data, such as documentation pages,"
                  " run unconfined.  Set"
                  " `eglot-trx-sandbox-backend' to `none' to accept this and"
                  " silence the warning.")))
       'none)
      (_ (error "No sandbox for %s; to do without one, set %s to `none'"
                system-type 'eglot-trx-sandbox-backend)))))

(defun eglot-trx-sandbox--program (name guidance)
  "Return the absolute name of the program NAME.
If it is not installed, signal an error with GUIDANCE."
  (or (executable-find name)
      (error "Program `%s' not found: %s, or set %s to `none' to do without a sandbox"
             name guidance 'eglot-trx-sandbox-backend)))

(defun eglot-trx-sandbox--emacs ()
  "Return the file name of this Emacs, symbolic links resolved."
  (file-truename (expand-file-name invocation-name invocation-directory)))

(defun eglot-trx-sandbox--emacs-paths (backend)
  "Return the paths that Emacs, run by BACKEND, needs to read.
These are the parts of its installation, which may be anywhere, and
`eglot-trx-sandbox-extra-paths'."
  `(,@(cond
       ((eq backend 'bwrap)
        ;; Not the directory: it may be that of all programs.
        (list (eglot-trx-sandbox--emacs)
              (alist-get 'dump-file-name (pdumper-stats))))
       ;; Emacs.app finds its files by its bundle, which it cannot open
       ;; without Info.plist and the bundle's directories.
       ((string-match "\\`\\(.*?\\.app\\)/Contents/MacOS/"
                      (eglot-trx-sandbox--emacs))
        (list (match-string 1 (eglot-trx-sandbox--emacs))))
       (t (list (file-name-directory (eglot-trx-sandbox--emacs)))))
    ;; Emacs.app ends if it sees its cached colors, Emacs.clr, but
    ;; cannot read them.  They are nothing secret.  They are in the home
    ;; directory of the user database, whatever HOME is.
    ,@(and (eq system-type 'darwin) (featurep 'ns)
           (list (expand-file-name
                  "Library/Colors"
                  (expand-file-name (concat "~" (user-login-name))))))
    ,lisp-directory ,data-directory ,exec-directory
    ;; The system's directory of native code.
    ,@(last (bound-and-true-p native-comp-eln-load-path))
    ,@eglot-trx-sandbox-extra-paths))

(defconst eglot-trx-sandbox--libraries
  '((bwrap "/usr/lib" "/usr/lib32" "/usr/lib64" "/lib" "/lib32" "/lib64"
           "/usr/local/lib" "/usr/local/lib64" "/etc/ld.so.cache"
           "/nix/store" "/gnu/store")
    ;; Of the system, Homebrew, MacPorts and Nix.  The LibreSSL of
    ;; Security.framework reads /etc/ssl/openssl.cnf when it is loaded,
    ;; and ends the program if it cannot; rustup is one that links it.
    (sandbox-exec "/usr/lib" "/usr/share" "/System/Library" "/usr/local"
                  "/opt/homebrew" "/opt/local" "/nix/store"
                  "/private/var/db/timezone" "/private/etc/ssl"))
  "The system's libraries, by backend.")

(defconst eglot-trx-sandbox--system
  '((bwrap "/usr" "/bin" "/sbin" "/etc/alternatives" "/etc/java"
           "/etc/passwd" "/etc/group" "/etc/localtime"
           ;; Software not from the distribution, and NixOS.
           "/opt" "/home/linuxbrew/.linuxbrew" "/run/current-system")
    (sandbox-exec "/usr" "/bin" "/sbin" "/Library/Developer"
                  "/Applications/Xcode.app" "/Library/Java" "/private/etc/passwd"
                  "/private/etc/localtime"))
  "What `system' has in addition to the libraries, by backend.")

(defconst eglot-trx-sandbox--network-paths
  '("/etc/resolv.conf" "/etc/hosts" "/etc/nsswitch.conf" "/etc/gai.conf"
    "/etc/services" "/etc/ssl" "/etc/pki" "/etc/ca-certificates"
    ;; macOS.
    "/Library/Keychains" "/System/Library/Keychains"
    "/System/Library/Security" "/private/var/db/mds"
    "/Library/Preferences/com.apple.security.plist")
  "What programs read to use the network: names and certificates.")

(defconst eglot-trx-sandbox--certificate-paths
  '("/etc/ssl" "/etc/pki" "/etc/ca-certificates" "/etc/crypto-policies")
  "What programs read to use TLS through a relay, which finds the names.")

(defun eglot-trx-sandbox--network-paths (profile)
  "Return the files that PROFILE, a plist, needs to use the network."
  (pcase (plist-get profile :network)
    ((or 'outbound 'full) eglot-trx-sandbox--network-paths)
    ('relay eglot-trx-sandbox--certificate-paths)))

(defun eglot-trx-sandbox--holds-home-p (path)
  "Return non-nil if PATH is the home directory, or holds it."
  (file-in-directory-p "~" path))

(defun eglot-trx-sandbox--program-paths (name)
  "Return the directories that the program NAME needs to run, a list.
These are where it is found, following symbolic links, and where it is
installed, as far as this is evident."
  (when-let* ((file (executable-find name)))
    (let* ((real (file-truename file))
           (bin (file-name-directory real))
           (prefix (file-name-directory (directory-file-name bin)))
           (paths (list bin)))
      (cl-loop repeat 20
               while file
               do (push (file-name-directory file) paths)
               (setq file (when-let* ((link (file-symlink-p file)))
                            (expand-file-name
                             link (file-truename (file-name-directory file))))))
      (cond
       ;; Packages of npm need those next to them.
       ((string-match "\\`.*?/node_modules/" real)
        (push (match-string 0 real) paths))
       ((and (equal "bin" (file-name-nondirectory (directory-file-name bin)))
             ;; Not where there are things of other programs.
             (not (member (abbreviate-file-name prefix)
                          '("~/.local/" "~/.cargo/" "~/.config/"))))
        (push prefix paths)))
      (delete-dups
       (cl-loop for path in paths
                if (not (eglot-trx-sandbox--holds-home-p path)) collect path
                ;; Not everything there, then.
                else if (equal path bin) collect real)))))

(defun eglot-trx-sandbox--argument-paths (command)
  "Return the files and directories that the arguments in COMMAND name."
  (cl-loop for argument in (cdr command)
           for path = (and (string-match "\\(?:\\`\\|[=:]\\)\\(/.*\\)" argument)
                           (match-string 1 argument))
           when (and path (file-exists-p path)
                     (not (eglot-trx-sandbox--holds-home-p path)))
           collect path))

(defun eglot-trx-sandbox--project-path (file project)
  "Return the name of FILE in PROJECT, or nil if it is not there.
That is, if symbolic links lead elsewhere: the project's files are not
to be trusted."
  (let ((path (expand-file-name file project)))
    (and (string-prefix-p (file-name-as-directory (file-truename project))
                          (file-truename path))
         path)))

(defun eglot-trx-sandbox--resolve-paths (paths command project &optional create)
  "Return PATHS with only file names and symbols that depend on the backend.
COMMAND is the one to run, and PROJECT the project's directory; both can
be nil.  With CREATE, create the directories that PATHS says to."
  (cl-loop
   for path in paths
   append
   (pcase path
     ('program (and command
                    (append (eglot-trx-sandbox--program-paths (car command))
                            (eglot-trx-sandbox--argument-paths command))))
     (`(program ,name) (eglot-trx-sandbox--program-paths name))
     (`(env ,variable ,default . ,files)
      (when-let* ((directory (or (getenv variable) default)))
        (if files
            (mapcar (lambda (file) (expand-file-name file directory)) files)
          (list directory))))
     ((or `(project ,_) `(option ,_))
      (when-let* ((file (if (eq (car path) 'project)
                            (and project
                                 (eglot-trx-sandbox--project-path
                                  (cadr path) project))
                          (cadr (member (cadr path) command)))))
        (when (and create (not (file-exists-p file)))
          (make-directory file t))
        (list file)))
     (`(call ,function) (funcall function project))
     (_ (list path)))))

(defun eglot-trx-sandbox--expand-paths (paths backend)
  "Return the absolute file names that PATHS stands for with BACKEND."
  (delete-dups
   (cl-loop
    for path in paths
    append (pcase path
             ('nil nil)
             ((pred stringp)
              (list (directory-file-name (expand-file-name path))))
             ('libraries (alist-get backend eglot-trx-sandbox--libraries))
             ('system (append (alist-get backend eglot-trx-sandbox--libraries)
                              (alist-get backend eglot-trx-sandbox--system)))
             ('emacs (eglot-trx-sandbox--expand-paths
                      (eglot-trx-sandbox--emacs-paths backend) backend))
             (_ (error "Unknown path in a sandbox profile: %S" path))))))

(defun eglot-trx-sandbox--environment (profile &optional home &rest more)
  "Return the value of `process-environment' that PROFILE, a plist, gives.
HOME is its private home directory, or nil.  MORE are more elements like
those of its property :environment."
  (let ((environment nil)
        (offline (not (memq (plist-get profile :network) '(outbound full)))))
    ;; The last value of a variable counts, so that profiles can change
    ;; those inherited.
    (dolist (variable (cl-loop for element in (plist-get profile :environment)
                               append (pcase element
                                        (`(offline . ,variables)
                                         (and offline variables))
                                        (`(default ,name ,file)
                                         (list (if (getenv name)
                                                   name
                                                 (concat name "="
                                                         (expand-file-name file)))))
                                        (_ (list element)))
                               into variables
                               finally return (append variables more)))
      (pcase-let ((`(,name . ,value) (split-string variable "=")))
        (setf (alist-get name environment nil nil #'equal)
              (if value
                  (string-replace
                   "{home}" (or home "") (substring variable (1+ (length name))))
                (getenv name)))))
    (cl-loop for (name . value) in (nreverse environment)
             when value collect (concat name "=" value))))

(defun eglot-trx-sandbox--home (profile project)
  "Return the private home directory of PROFILE, a plist, or nil.
It is that for the directory PROJECT, if non-nil.  Create it if needed."
  (when-let* ((name (plist-get profile :home)))
    (let ((directory (expand-file-name name eglot-trx-sandbox-home-directory)))
      (when project
        (let ((project (directory-file-name (file-truename project))))
          (setq directory
                (expand-file-name
                 (format "%s-%s" (file-name-nondirectory project)
                         (substring (secure-hash 'sha256 project) 0 12))
                 directory))))
      (with-file-modes #o700
        (make-directory directory t))
      (file-truename directory))))

(defvar eglot-trx-sandbox--session-directory nil
  "This session's directory of files for sandboxes, or nil.")

(defun eglot-trx-sandbox--delete-session-directory ()
  "Delete this session's files for sandboxes."
  (when eglot-trx-sandbox--session-directory
    (ignore-errors
      (delete-directory eglot-trx-sandbox--session-directory t))
    (setq eglot-trx-sandbox--session-directory nil)))

(defun eglot-trx-sandbox--session-directory ()
  "Return this session's directory of files for sandboxes."
  ;; It may have been cleaned up in a long session.
  (unless (and eglot-trx-sandbox--session-directory
               (file-directory-p eglot-trx-sandbox--session-directory))
    (setq eglot-trx-sandbox--session-directory
          (file-truename (make-temp-file "eglot-trx-sandboxes" t)))
    (add-hook 'kill-emacs-hook #'eglot-trx-sandbox--delete-session-directory))
  eglot-trx-sandbox--session-directory)

;;;;; bubblewrap

(defconst eglot-trx-sandbox--bwrap-bases
  '((minimal
     ;; No sockets, processes, writable files or generated code.  Threads
     ;; are there because GLib ends Emacs if it cannot create its own.
     :system-calls (deny-except start basic memory information read-files
                                descriptors threads))
    (general
     :system-calls (allow-except kernel keyring mount namespaces tracing debug
                                 io-uring numa terminal-input rare-sockets
                                 processes writable-code)
     ;; Bubblewrap needs it to run the program.
     :allow ((execve))
     :options ("--proc" "/proc")))
  "What the bases of profiles are for bubblewrap: (BASE . PLIST).
The properties are those of :bwrap in profiles.")

(defconst eglot-trx-sandbox--bwrap-capabilities
  '((subprocesses processes signals)
    (jit writable-code)
    (debug debug)
    (nested-sandbox namespaces mount))
  "The groups of system calls that each capability needs.")

(defun eglot-trx-sandbox--bwrap-settings (profile)
  "Return the settings for bubblewrap of PROFILE, a plist.
They are a plist like :bwrap in profiles."
  (let ((properties (alist-get :bwrap eglot-trx-sandbox--nested))
        (needed (append
                 (pcase (plist-get profile :network)
                   ('nil nil)
                   ('relay '(unix-client))
                   (_ '(sockets)))
                 (cl-loop for capability in (plist-get profile :capabilities)
                          append (alist-get
                                  capability
                                  eglot-trx-sandbox--bwrap-capabilities)))))
    (eglot-trx-sandbox--merge
     (eglot-trx-sandbox--merge
      (alist-get (plist-get profile :base) eglot-trx-sandbox--bwrap-bases)
      (list :allow needed) properties)
     (plist-get profile :bwrap) properties)))

(defun eglot-trx-sandbox--filter-file (filter)
  "Return the name of a file with FILTER, a unibyte string."
  (let ((file (expand-file-name (concat "filter-" (secure-hash 'sha256 filter))
                                (eglot-trx-sandbox--session-directory)))
        (coding-system-for-write 'binary))
    (unless (file-exists-p file)
      (write-region filter nil file nil 'silent))
    file))

(defun eglot-trx-sandbox--filtered-p (profile)
  "Return non-nil if system calls are filtered for PROFILE, a plist."
  (and (eglot-trx-seccomp-architecture)
       (not (eq 'unfiltered (plist-get (eglot-trx-sandbox--bwrap-settings profile)
                                       :system-calls)))))

(defvar eglot-trx-sandbox--disable-userns (make-hash-table :test #'equal)
  "Whether programs bwrap, by file name, support --disable-userns.")

(defun eglot-trx-sandbox--disable-userns-p (bwrap)
  "Return non-nil if the program BWRAP supports --disable-userns."
  (eq 'yes
      (with-memoization (gethash bwrap eglot-trx-sandbox--disable-userns)
        (if (and (zerop (logand #o4000 (or (file-modes bwrap) 0)))
                 (with-temp-buffer
                   (let ((default-directory "/"))
                     (call-process bwrap nil t nil "--help"))
                   (goto-char (point-min))
                   (search-forward "--disable-userns" nil t)))
            'yes
          'no))))

(defun eglot-trx-sandbox--bwrap-home (profile home)
  "Return the real home directory, for HOME to be mounted there.
HOME is the private one of PROFILE, a plist; return nil if it is nil."
  (when home
    (let ((real (directory-file-name (expand-file-name "~"))))
      (when (or (equal real "/")
                (member real (eglot-trx-sandbox--expand-paths
                              (append (plist-get profile :read)
                                      (plist-get profile :write))
                              'bwrap)))
        (error "A sandbox with its own home directory cannot have %s, too" real))
      real)))

(defun eglot-trx-sandbox--within-p (path directories)
  "Return the one of DIRECTORIES that PATH is in by name, or is, or nil."
  (cl-find-if (lambda (directory)
                (or (equal path directory)
                    (string-prefix-p (file-name-as-directory directory) path)))
              directories))

(defun eglot-trx-sandbox--bwrap-mounts (read write)
  "Return the options for bubblewrap to have the paths READ and WRITE.
The value is a list of (PATH OPTION SOURCE).

Paths that are symbolic links to something that can be read anyway stay
links.  In particular, /bin is one to /usr/bin on many systems, and
programs that look for their files next to where they are, as GCC does,
would not find them if it were a directory in /."
  (let* ((links (cl-loop
                 for path in read
                 for target = (and (file-symlink-p path) (file-truename path))
                 when (and target
                           (eglot-trx-sandbox--within-p
                            target (cl-remove-if #'file-symlink-p read))
                           ;; Changing the link must not be possible.
                           (not (eglot-trx-sandbox--within-p path write)))
                 collect (cons path target)))
         (names (mapcar #'car links)))
    (cl-flet ((name (path)
                ;; Bubblewrap cannot create what is in a link before its
                ;; target is there.
                (if-let* ((link (eglot-trx-sandbox--within-p path names)))
                    (concat (alist-get link links nil nil #'equal)
                            (substring path (length link)))
                  path)))
      (append
       (cl-loop for (path . target) in links
                ;; Otherwise, it comes with the directory it is in.
                unless (eglot-trx-sandbox--within-p
                        (directory-file-name (file-name-directory path)) read)
                collect (list path "--symlink" target))
       (cl-loop for path in read
                unless (assoc path links)
                collect (list (name path) "--ro-bind-try" path))
       (cl-loop for path in write
                collect (list (name path) "--bind-try" path))))))

(defun eglot-trx-sandbox--bwrap (profile command directory home)
  "Return how to run COMMAND in DIRECTORY with bubblewrap.
PROFILE is a plist, and HOME its private home directory or nil.  The
value is that of `eglot-trx-sandbox-wrap'."
  (let* ((bwrap (eglot-trx-sandbox--program
                 "bwrap" "install bubblewrap (the package `bubblewrap' of most distributions)"))
         (prlimit (executable-find "prlimit"))
         (settings (eglot-trx-sandbox--bwrap-settings profile))
         (memory (plist-get profile :memory))
         (filter (and (eglot-trx-sandbox--filtered-p profile)
                      (eglot-trx-sandbox--filter-file
                       (eglot-trx-seccomp-filter
                        (plist-get settings :system-calls)
                        (plist-get settings :allow)))))
         (real-home (eglot-trx-sandbox--bwrap-home profile home))
         (write (eglot-trx-sandbox--expand-paths
                 (plist-get profile :write) 'bwrap))
         (read (cl-set-difference
                (eglot-trx-sandbox--expand-paths
                 (append (plist-get profile :read)
                         (eglot-trx-sandbox--network-paths profile))
                 'bwrap)
                write :test #'equal)))
    (cons
     (append
      ;; Bubblewrap reads the filter from a file descriptor, which
      ;; `make-process' cannot pass.
      (when filter
        (list (eglot-trx-sandbox--program "sh" "it is needed to run bubblewrap")
              "-c" "exec \"$@\" 9<\"$0\"" filter))
      (when prlimit
        `(,prlimit ,@(and memory (list (format "--as=%d" memory)))
                   "--core=0" "--"))
      (list bwrap "--unshare-all" "--die-with-parent" "--new-session"
            "--cap-drop" "ALL")
      ;; Otherwise, it has a loopback interface of its own.
      (when (memq (plist-get profile :network) '(outbound full))
        '("--share-net"))
      (when filter '("--seccomp" "9"))
      (when (and (not (eglot-trx-sandbox--can-p profile 'nested-sandbox))
                 (eglot-trx-sandbox--disable-userns-p bwrap))
        '("--unshare-user" "--disable-userns"))
      '("--dev" "/dev")
      (when (plist-get profile :tmp) '("--tmpfs" "/tmp" "--tmpfs" "/dev/shm"))
      (plist-get settings :options)
      ;; Directories come before what is in them, which would otherwise be
      ;; hidden.
      (cl-loop for (to option from)
               in (sort (append
                         (eglot-trx-sandbox--bwrap-mounts read write)
                         ;; By its own name, too, for names of files in
                         ;; it that are valid outside.
                         (and home
                              (list (list real-home "--bind" home)
                                    (list home "--bind" home))))
                        :key #'car)
               append (list option from to))
      (list "--remount-ro" "/dev" "--remount-ro" "/"
            "--chdir" (or directory "/") "--")
      command)
     (apply #'eglot-trx-sandbox--environment profile home
            (and home (list (concat "HOME=" real-home)))))))

;;;;; sandbox-exec

;; The language of its profiles is not documented.  The rules here are
;; based on those of Chromium (sandbox/policy/mac/) and OpenAI Codex
;; (codex-rs/sandboxing/src/).

(defconst eglot-trx-sandbox--seatbelt-services
  '((general "com.apple.system.opendirectoryd.libinfo"
             "com.apple.system.opendirectoryd.membership"
             "com.apple.system.notification_center" "com.apple.bsd.dirhelper"
             "com.apple.logd" "com.apple.system.logger"
             "com.apple.PowerManagement.control"
             ;; To watch files.
             "com.apple.FSEvents")
    ;; Certificates, names and the configuration of the network.
    (network "com.apple.SecurityServer" "com.apple.networkd"
             "com.apple.ocspd" "com.apple.trustd.agent"
             "com.apple.SystemConfiguration.DNSConfiguration"
             "com.apple.SystemConfiguration.configd"))
  "Names of the services of macOS that sandboxed programs can use.")

(defun eglot-trx-sandbox--seatbelt-lookup (name)
  "Return the rule to use `eglot-trx-sandbox--seatbelt-services' of NAME."
  (format "(allow mach-lookup %s)"
          (mapconcat (lambda (service) (format "(global-name %S)" service))
                     (alist-get name eglot-trx-sandbox--seatbelt-services)
                     " ")))

(defun eglot-trx-sandbox--seatbelt-network (access &optional socket)
  "Return the rules, a list, for ACCESS to the network.
SOCKET is the file name of the socket for the access `relay'."
  (cons
   "(deny network*)"
   (append
    (pcase access
      ('loopback
       '("(allow network-bind network-inbound (local ip \"localhost:*\"))"
         "(allow network-outbound (remote ip \"localhost:*\"))"))
      ('outbound '("(allow network-outbound (remote tcp) (remote udp))"))
      ('full '("(allow network*)"))
      ('relay (and socket
                   ;; Rules apply to names without symbolic links.
                   (list (format "(allow network-outbound (literal %S))"
                                 (substring-no-properties
                                  (file-truename socket)))))))
    (when (memq access '(outbound full))
      `("(allow network-outbound (literal \"/private/var/run/mDNSResponder\"))"
        "(allow system-socket (require-all (socket-domain AF_SYSTEM) (socket-protocol 2)))"
        ,(eglot-trx-sandbox--seatbelt-lookup 'network))))))

(defun eglot-trx-sandbox--seatbelt-paths (paths)
  "Return the filters, a string, for the PATHS that exist."
  (mapconcat (lambda (path)
               ;; Rules apply to names without symbolic links.
               (let ((name (file-truename path)))
                 (format "(%s %S)"
                         (if (file-directory-p name) "subpath" "literal")
                         (substring-no-properties name))))
             (cl-remove-if-not #'file-exists-p paths) " "))

(defun eglot-trx-sandbox--seatbelt-profile (profile program)
  "Return the profile for sandbox-exec, a string, to run PROGRAM.
PROFILE is a plist."
  (let* ((writable (eglot-trx-sandbox--expand-paths
                    (plist-get profile :write) 'sandbox-exec))
         (readable (cl-set-difference
                    (eglot-trx-sandbox--expand-paths
                     (append (plist-get profile :read)
                             (eglot-trx-sandbox--network-paths profile))
                     'sandbox-exec)
                    writable :test #'equal))
         (write (eglot-trx-sandbox--seatbelt-paths writable))
         (read (eglot-trx-sandbox--seatbelt-paths readable))
         ;; In writable directories, but only to be read.
         (protected (eglot-trx-sandbox--seatbelt-paths
                     (cl-remove-if-not
                      (lambda (path)
                        (cl-some (lambda (directory)
                                   (file-in-directory-p path directory))
                                 writable))
                      readable))))
    (string-join
     `("(version 1)" "(deny default)"
       ;; What any program needs to start.
       "(import \"system.sb\")"
       ,@(eglot-trx-sandbox--seatbelt-network (plist-get profile :network)
                                              (plist-get profile :socket))
       "(allow sysctl-read)"
       ;; Names and attributes, but not contents: finding the name of a
       ;; file without symbolic links needs this.
       "(allow file-read-metadata)"
       ,(format "(allow file-read* (literal \"/\") %s)" read)
       ;; Without filters, a rule would apply to all files.
       ,@(unless (string-empty-p write)
           (list (format "(allow file-read* file-write* %s)" write)))
       ;; The last rule that applies counts.
       ,@(unless (string-empty-p protected)
           (list (format "(deny file-write* %s)" protected)))
       ,(cond
         ((eglot-trx-sandbox--can-p profile 'subprocesses)
          "(allow process-exec process-fork)")
         ;; As with bubblewrap, running another program in the process
         ;; is not creating one: wrappers, such as scripts of Homebrew,
         ;; do it.
         ((eq (plist-get profile :base) 'general) "(allow process-exec)")
         (t (format "(allow process-exec (literal %S))"
                    (substring-no-properties (file-truename program)))))
       ,@(when (eglot-trx-sandbox--can-p profile 'debug)
           '("(allow mach-priv-task-port (target same-sandbox))"))
       ,@(when (eq (plist-get profile :base) 'general)
           `("(allow signal process-info* (target same-sandbox))"
             "(allow ipc-posix-sem)" "(allow ipc-posix-shm)"
             ;; Java finds the kind of processor by this.
             "(allow sysctl-write (sysctl-name \"kern.grade_cputype\"))"
             ,(eglot-trx-sandbox--seatbelt-lookup 'general)))
       ,@(plist-get (plist-get profile :seatbelt) :rules)
       "")
     "\n")))

(defvar eglot-trx-sandbox--shim-directory "/usr/bin/"
  "Where the shims of Xcode's programs are.")

(defvar eglot-trx-sandbox--shims (make-hash-table :test #'equal)
  "The programs that shims run, by the shims' file names.")

(defun eglot-trx-sandbox--unshim (program)
  "Return the program that PROGRAM runs if it is a shim of Xcode's.
Otherwise, return PROGRAM.  Programs such as /usr/bin/clangd only run
the one of the developer tools chosen, which a sandbox would have to let
them start; this runs that directly, as `xcrun --find' says."
  (if (not (equal (file-name-directory (file-truename program))
                  eglot-trx-sandbox--shim-directory))
      program
    (with-memoization (gethash program eglot-trx-sandbox--shims)
      (or (when-let* ((xcrun (executable-find "xcrun")))
            (with-temp-buffer
              (let ((default-directory "/"))
                (when (eql 0 (call-process xcrun nil '(t nil) nil "--find"
                                           (file-name-nondirectory program)))
                  (let ((found (string-trim (buffer-string))))
                    (and (file-name-absolute-p found)
                         (file-executable-p found)
                         (not (equal (file-truename found)
                                     (file-truename program)))
                         found))))))
          program))))

(defvar eglot-trx-sandbox--sdk nil
  "The SDK of macOS that `xcrun' chooses, or `none', once known.")

(defun eglot-trx-sandbox--sdk-environment (environment)
  "Return ENVIRONMENT with SDKROOT, as a shim of Xcode's would set it.
Compilers and clangd run xcrun to find the SDK otherwise, which they
cannot without subprocesses.  Leave a value in ENVIRONMENT alone."
  (unless eglot-trx-sandbox--sdk
    (setq eglot-trx-sandbox--sdk
          (or (when-let* ((xcrun (executable-find "xcrun")))
                (with-temp-buffer
                  (let ((default-directory "/"))
                    (when (eql 0 (call-process xcrun nil '(t nil) nil
                                               "--show-sdk-path"))
                      (let ((sdk (string-trim (buffer-string))))
                        (and (file-name-absolute-p sdk)
                             (file-directory-p sdk)
                             sdk))))))
              'none)))
  (if (or (eq eglot-trx-sandbox--sdk 'none)
          (cl-some (lambda (v) (string-prefix-p "SDKROOT=" v)) environment))
      environment
    (cons (concat "SDKROOT=" eglot-trx-sandbox--sdk) environment)))

(defun eglot-trx-sandbox--mirror (home paths)
  "Make the PATHS in the home directory appear in HOME, the private one.
HOME gets symbolic links to them, by the same names relative to it as
relative to the home directory, so that programs looking there find
them.  This is what bubblewrap does by mounting HOME at the home
directory.  The links give no access: the rules of sandbox-exec apply to
the files that they lead to.

Return the links, and the directories in HOME leading to them, which the
sandbox must protect: the program can write in HOME, and could make
Emacs create links elsewhere, or replace them."
  (let ((real (directory-file-name (expand-file-name "~")))
        (mirrored nil)
        (protected nil))
    (dolist (path (sort (copy-sequence paths) :key #'length))
      (when (and (file-exists-p path)
                 (eglot-trx-sandbox--within-p path (list real))
                 (not (equal path real))
                 ;; Not HOME, nor what holds it or is in it.
                 (not (eglot-trx-sandbox--within-p home (list path)))
                 (not (eglot-trx-sandbox--within-p path (list home)))
                 ;; It is there with what holds it.
                 (not (eglot-trx-sandbox--within-p path mirrored)))
        (let* ((names (split-string (file-relative-name path real) "/" t))
               (directory home)
               (link nil))
          (when (catch 'refused
                  (dolist (name (butlast names))
                    (setq directory (expand-file-name name directory))
                    (unless (or (file-symlink-p directory)
                                (file-exists-p directory))
                      (ignore-errors (make-directory directory)))
                    ;; What the program made there is not to be trusted.
                    (when (or (file-symlink-p directory)
                              (not (file-directory-p directory)))
                      (throw 'refused nil))
                    (push directory protected))
                  t)
            (setq link (expand-file-name (car (last names)) directory))
            (unless (equal (file-symlink-p link) path)
              ;; What is there, the program made: keep it, but aside.
              (when (or (file-symlink-p link) (file-exists-p link))
                (rename-file link (make-temp-name (concat link ".shadowed-"))))
              (make-symbolic-link path link)
              ;; Directories may have been replaced by links meanwhile.
              (unless (equal (file-truename directory) directory)
                (delete-file link)
                (error "Not mirroring %s in %s, which was changed" path home)))
            (push link protected)
            (push path mirrored)))))
    (delete-dups (nreverse protected))))

(defun eglot-trx-sandbox--java-options (environment home)
  "Return ENVIRONMENT, with Java told that its home directory is HOME.
Java finds it in the user database, not in HOME."
  (let* ((variable (cl-find-if (lambda (v) (string-prefix-p "JDK_JAVA_OPTIONS=" v))
                               environment))
         ;; Options there are separated by spaces, but can be quoted.
         (mark (cond ((not (string-search "\"" home)) "\"")
                     ((not (string-search "'" home)) "'"))))
    (if (not mark)
        environment
      (cons (concat (or variable "JDK_JAVA_OPTIONS=")
                    (and variable " ")
                    "-Duser.home=" mark home mark)
            (delete variable (copy-sequence environment))))))

(defun eglot-trx-sandbox--seatbelt (profile command directory home)
  "Return how to run COMMAND in DIRECTORY with sandbox-exec.
PROFILE is a plist, and HOME its private home directory or nil.  The
value is that of `eglot-trx-sandbox-wrap'."
  (let* ((sandbox-exec (eglot-trx-sandbox--program
                        "sandbox-exec" "it should come with macOS, in /usr/bin"))
         (found (or (executable-find (car command))
                    (error "Program `%s' not found" (car command))))
         (program (eglot-trx-sandbox--unshim found))
         (tmp (and (plist-get profile :tmp)
                   (let ((temporary-file-directory
                          (eglot-trx-sandbox--session-directory)))
                     (make-temp-file "tmp-" t))))
         (protected (and home
                         (eglot-trx-sandbox--mirror
                          home (eglot-trx-sandbox--expand-paths
                                (append (plist-get profile :read)
                                        (plist-get profile :write))
                                'sandbox-exec))))
         (environment
          (apply #'eglot-trx-sandbox--environment profile home
                 (append (and home (list (concat "HOME=" home)))
                         (and tmp (list (concat "TMPDIR=" tmp "/")))))))
    (cons
     ;; As with bubblewrap, by default in /: the current directory may be
     ;; one that cannot be read, and Emacs, for one, does not start then.
     `(,(eglot-trx-sandbox--program "sh" "it is needed to run programs")
       "-c" "cd \"$0\" && exec \"$@\"" ,(or directory "/")
       ,sandbox-exec "-p"
       ,(eglot-trx-sandbox--seatbelt-profile
         (eglot-trx-sandbox--merge
          profile
          (list :write (list home tmp)
                :seatbelt
                (list :rules
                      (and protected
                           (list (format "(deny file-write* %s)"
                                         (mapconcat
                                          (lambda (path)
                                            (format "(literal %S)"
                                                    (substring-no-properties path)))
                                          protected " ")))))))
         program)
       ,program ,@(cdr command))
     (let ((environment (if (equal program found)
                            environment
                          (eglot-trx-sandbox--sdk-environment environment))))
       (if home
           (eglot-trx-sandbox--java-options environment home)
         environment)))))

;;;; What backends can do

(defun eglot-trx-sandbox--support (profile backend)
  "Return how BACKEND fares with the settings of PROFILE, a plist.
The value is a list of (SETTING STATUS NOTE).  STATUS is

- `ok';
- `limited': something allowed does not work for all programs;
- `unavailable': something allowed does not work;
- `unenforced': something not allowed is possible, at least partly.

NOTE is a string that says more, or nil."
  (let ((network (plist-get profile :network))
        (memory (plist-get profile :memory)))
    (cl-flet ((capability (name granted denied)
                (cons name (if (eglot-trx-sandbox--can-p profile name)
                               granted
                             denied))))
      (pcase backend
        ('bwrap
         (let* ((filtered (eglot-trx-sandbox--filtered-p profile))
                (bwrap (executable-find "bwrap"))
                (denied (if filtered
                            '(ok)
                          '(unenforced "system calls are not filtered"))))
           `((hidden-files ok)
             (network ,@(if (eq network 'outbound)
                            '(unenforced "it can accept connections, too")
                          '(ok)))
             ,(capability 'subprocesses '(ok) denied)
             ,(capability 'jit '(ok) denied)
             ,(capability 'debug '(ok) denied)
             ,(capability 'nested-sandbox '(ok)
                          (if (and bwrap (eglot-trx-sandbox--disable-userns-p bwrap))
                              '(ok)
                            denied))
             (home ok)
             (tmp ok)
             (memory ,@(if (or (null memory) (executable-find "prlimit"))
                           '(ok)
                         '(unenforced "the program prlimit is not installed")))
             (system-calls
              ,@(cond
                 (filtered '(ok))
                 ((eglot-trx-seccomp-architecture)
                  '(unenforced "the profile does not filter them"))
                 (t (list 'unenforced (format "there are no filters for %s"
                                              system-configuration))))))))
        ('sandbox-exec
         `((hidden-files unenforced
                         "names and attributes of all files can be seen")
           (network ,@(if (eq network 'loopback)
                          '(unenforced "it can connect to other programs on this machine")
                        '(ok)))
           (subprocesses ok)
           ,(capability 'jit '(ok) '(unenforced "macOS does not prevent it"))
           ,(capability 'debug '(limited "macOS restricts debugging further")
                        '(ok))
           ,(capability 'nested-sandbox
                        '(unavailable "sandboxes of macOS cannot be nested")
                        '(ok))
           (home ,@(if (plist-get profile :home)
                       '(limited "programs that find it in the user database, not in HOME, do not use it; Java is told about it")
                     '(ok)))
           (tmp ,@(if (plist-get profile :tmp)
                      '(limited "programs that ignore TMPDIR do not use it")
                    '(ok)))
           (memory ,@(if memory
                         '(unenforced "macOS has no such limit")
                       '(ok)))))
        (_ (mapcar (lambda (limit)
                     (list limit 'unenforced "there is no sandbox"))
                   eglot-trx-sandbox--limits))))))

(defvar eglot-trx-sandbox--limits-warned nil
  "The warnings about restrictions not enforced that were shown.")

(defun eglot-trx-sandbox--check-support (name profile backend)
  "Check that BACKEND can do what PROFILE, a plist named NAME, says.
Signal an error if it cannot grant something, or not enforce something
and PROFILE is strict; otherwise warn about the latter, once."
  (let* ((support (eglot-trx-sandbox--support profile backend))
         (accepted (plist-get profile :accept))
         (unenforced (cl-loop for (setting status note) in support
                              when (and (eq status 'unenforced)
                                        (not (memq setting accepted)))
                              collect (cons setting note))))
    (pcase-dolist (`(,setting ,status ,note) support)
      (when (eq status 'unavailable)
        (error "Sandbox profile `%s' needs `%s', but %s" name setting note)))
    (when (and unenforced
               ;; No sandbox is the user's choice, or was warned about.
               (or (not (eq backend 'none)) (plist-get profile :strict)))
      (let ((message
             (format "Sandbox profile `%s' is not fully enforced by %s: %s.  To accept this, add (%s :accept %S) to `eglot-trx-sandbox-profiles'."
                     name backend
                     (mapconcat (pcase-lambda (`(,setting . ,note))
                                  (format "%s (%s)" setting note))
                                unenforced ", ")
                     name (mapcar #'car unenforced))))
        (cond
         ((plist-get profile :strict) (error "%s" message))
         ((not (member message eglot-trx-sandbox--limits-warned))
          (push message eglot-trx-sandbox--limits-warned)
          (display-warning 'eglot-trx message)))))))

(defun eglot-trx-sandbox-describe-profile (name)
  "Show what the sandbox profile NAME allows, and how that is enforced here."
  (interactive
   (list (intern (completing-read
                  "Sandbox profile: "
                  (delete-dups
                   (mapcar #'car (append eglot-trx-sandbox-profiles
                                         eglot-trx-sandbox--defined)))
                  nil t))))
  (let* ((profile (eglot-trx-sandbox-profile name))
         (backend (eglot-trx-sandbox--backend))
         (accepted (plist-get profile :accept)))
    (with-help-window (help-buffer)
      (princ (format "Sandbox profile `%s', enforced by %s\n\n" name
                     (if (eq backend 'none) "nothing" backend)))
      (cl-loop for (key value) on profile by #'cddr
               do (princ (format "%-15s %S\n" key value)))
      (princ "\nWhat it can read, besides the program and its project:\n")
      (dolist (path (eglot-trx-sandbox--expand-paths
                     (eglot-trx-sandbox--resolve-paths
                      (append (plist-get profile :read)
                              (eglot-trx-sandbox--network-paths profile))
                      nil nil)
                     backend))
        (when (file-exists-p path)
          (princ (format "  %s\n" path))))
      (princ "\nHow it is enforced:\n")
      (pcase-dolist (`(,setting ,status ,note)
                     (eglot-trx-sandbox--support profile backend))
        (princ (format "  %-15s %-8s %s%s%s\n" setting
                       (cond
                        ((not (assq setting eglot-trx-sandbox-capabilities)) "")
                        ((eglot-trx-sandbox--can-p profile setting) "allowed")
                        (t "denied"))
                       status
                       (if note (format ": %s" note) "")
                       (if (and (eq status 'unenforced) (memq setting accepted))
                           " (accepted)"
                         "")))))))

;;;; Running programs

(cl-defun eglot-trx-sandbox-wrap (name command
                                          &key read write project external directory
                                          socket)
  "Return how to run COMMAND, a list of strings, in a sandbox.
NAME is that of a sandbox profile.  The value is
\(COMMAND . ENVIRONMENT): the command to run instead, and the value that
`process-environment' must have to do so.  As that may change HOME, bind
`default-directory' to a name without \"~\", too.  See also
`eglot-trx-sandbox-command'.

PROJECT is the directory of the project that COMMAND is for; the
profile says how it can be accessed.  EXTERNAL are more directories that
belong to it, only to be read, if the profile gives access to it.  READ
and WRITE are more paths to read, or to read and write.  DIRECTORY is
where COMMAND runs, by default PROJECT; without a sandbox it runs in
`default-directory'.  SOCKET is the file name of the Unix socket that a
profile with the :network `relay' needs.

Signal an error if there is no sandbox and `eglot-trx-sandbox-backend'
does not allow that, or if the sandbox cannot do what the profile needs."
  (let* ((backend (eglot-trx-sandbox--backend))
         (profile (eglot-trx-sandbox--merge (eglot-trx-sandbox-profile name)
                                            (list :read read :write write)))
         (project (and project
                       (directory-file-name (expand-file-name project))))
         (directory (if directory
                        (directory-file-name (expand-file-name directory))
                      project))
         ;; Programs may use either name.
         (projects (and project (list project (file-truename project))))
         (access (plist-get profile :project)))
    (unless (memq backend '(bwrap sandbox-exec none))
      (error "Unknown `eglot-trx-sandbox-backend': %S" backend))
    (if (eq 'relay (plist-get profile :network))
        ;; Where there is no sandbox, there may be no Unix sockets either.
        (unless (or socket (eq backend 'none))
          (error "Sandbox profile `%s' needs a socket to connect to" name))
      (when socket
        (error "Sandbox profile `%s' does not use a socket" name)))
    (eglot-trx-sandbox--check-support name profile backend)
    (if (eq backend 'none)
        ;; Windows programs do not run without some of the environment.
        (cons command process-environment)
      (when (and project access)
        (dolist (root (cons project external))
          (when (eglot-trx-sandbox--holds-home-p root)
            (error "Not running %s in a sandbox for %s, which has your home directory"
                   (car command) root))))
      (cl-flet ((resolve (key create &rest more)
                  (append (eglot-trx-sandbox--resolve-paths
                           (plist-get profile key) command project create)
                          more)))
        (setq profile
              (plist-put
               (plist-put profile :read
                          (apply #'resolve :read nil
                                 (append
                                  (if (eq access 'write)
                                      (mapcar (lambda (project)
                                                (expand-file-name ".git" project))
                                              projects)
                                    (and access projects))
                                  (and access external)
                                  (and access (mapcar #'file-truename external)))))
               :write (apply #'resolve :write t
                             (and (eq access 'write) projects)))))
      (when socket
        ;; To see it, for bubblewrap; its rule is that of the network, for
        ;; sandbox-exec.
        (setq profile (plist-put profile :read
                                 (cons socket (plist-get profile :read)))
              profile (plist-put profile :socket socket)))
      (funcall (if (eq backend 'bwrap)
                   #'eglot-trx-sandbox--bwrap
                 #'eglot-trx-sandbox--seatbelt)
               profile command directory
               (eglot-trx-sandbox--home profile project)))))

(defun eglot-trx-sandbox-command (name command &rest args)
  "Return the command that runs COMMAND in a sandbox.
It is like that of `eglot-trx-sandbox-wrap', which gets NAME, COMMAND and
ARGS, but sets the environment itself.  So, it is for when something
else starts the process; that must be with the current value of
`process-environment'."
  (pcase-let ((`(,wrapped . ,environment)
               (apply #'eglot-trx-sandbox-wrap name command args)))
    (if (eq environment process-environment)
        wrapped
      ;; Not with `env -i', which would need all values as arguments, for
      ;; all users of the machine to see.
      (let ((names (delete-dups
                    (cons "DISPLAY" ; Emacs may add it.
                          (mapcar (lambda (variable)
                                    (car (split-string variable "=")))
                                  process-environment)))))
        (append
         (list (eglot-trx-sandbox--program "env" "it is needed to run programs"))
         (cl-loop for name in names
                  unless (cl-some (lambda (variable)
                                    (string-prefix-p (concat name "=") variable))
                                  environment)
                  append (list "-u" name))
         (cl-loop for variable in environment
                  for (name . _) = (split-string variable "=")
                  unless (equal variable (concat name "=" (getenv name)))
                  collect variable)
         wrapped)))))

(provide 'eglot-trx-sandbox-profile)
;;; eglot-trx-sandbox-profile.el ends here
