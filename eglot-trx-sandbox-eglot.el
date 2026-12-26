;;; eglot-trx-sandbox-eglot.el --- Run language servers in a sandbox  -*- lexical-binding: t; -*-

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

;; `eglot-trx-sandbox-mode' makes Eglot run the language servers in
;; `eglot-trx-sandbox-servers' confined by the profiles defined here; see
;; quicksand.el about profiles.  Other servers, those on
;; remote machines, and those Eglot connects to over the network run as
;; usual.
;;
;; Servers run code of the project (build scripts, procedural macros,
;; plugins of build tools) and parse whatever is in it.  So, by default
;;
;; - they can only read the project, since it is Emacs that makes the
;;   changes they propose.  The exceptions are Cargo.lock, clangd's index,
;;   and jdtls, which writes the output of builds.
;; - they have no access to the network.  They see the dependencies that
;;   were downloaded, but cannot download any.
;; - of the home directory, they only see the parts named here, which
;;   have no credentials.  What they write there, such as caches, goes to
;;   a directory of their own for each project.
;;
;; The project is what project.el says, as for Eglot: the directories that
;; `project-root' and `project-external-roots' return, which Eglot also
;; tells the server are its workspace.
;;
;; Eglot runs the command that `eglot--cmd' returns, also when it
;; reconnects, so advising it is enough.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'project)
(require 'eglot-trx)
(require 'quicksand)
(require 'eglot-trx-sandbox)

(declare-function eglot-trx-jdtls--bundles "eglot-trx-jdtls")

(defcustom eglot-trx-sandbox-servers
  '((eglot-trx-rust-analyzer "rust-analyzer")
    (eglot-trx-gopls "gopls")
    (eglot-trx-clangd "clangd\\(?:-[0-9.]+\\)?")
    (eglot-trx-ty "ty" "server")
    (eglot-trx-zuban "zuban" "server")
    (eglot-trx-typescript "tsc\\|tsgo" "--lsp")
    (eglot-trx-jdtls "jdtls\\|org\\.eclipse\\.equinox\\.launcher.*\\.jar")
    (eglot-trx-stratalsp "stratalsp"))
  "The language servers that `eglot-trx-sandbox-mode' runs in a sandbox.
Each element is (PROFILE PROGRAM ARGUMENT...): the name of a sandbox
profile, a regexp for the name of the server's program, without
directories, and arguments that follow it.  The first that matches
counts.  PROGRAM may be anywhere in the command, so that servers run by
other programs are not missed; those programs are in the sandbox, too.

Remove an element to run its server without a sandbox.  To change what a
server may do, see `quicksand-profiles'."
  :type '(repeat (cons (symbol :tag "Profile")
                       (cons (regexp :tag "Program")
                             (repeat :tag "Arguments" string))))
  :group 'eglot-trx-sandbox
  :risky t)

;; Defined below.
(defvar eglot-trx-sandbox-mode)

;;;; Profiles

;; The base of the profiles of servers.
(quicksand-define-profile 'eglot-trx-language-server
  :base 'general
  ;; They propose changes, but Emacs makes them.
  :project 'read
  :read '(system program)
  :tmp t
  :environment '("HOME" "PATH" "LANG" "LC_ALL" "LC_CTYPE" "USER" "LOGNAME" "TZ")
  ;; The latter is not enforced on macOS.
  :accept '(hidden-files jit))

(defun eglot-trx-sandbox--cargo-lock (project)
  "Return the Cargo.lock of the directory PROJECT, a list, if it has crates.
Create it if needed: Cargo cannot, as it can only write the file."
  (when-let* ((project)
              ((file-exists-p (expand-file-name "Cargo.toml" project)))
              (file (quicksand-project-path "Cargo.lock" project)))
    (unless (file-exists-p file)
      (write-region "" nil file nil 'silent nil 'excl))
    (list file)))

(quicksand-define-profile 'eglot-trx-rust-analyzer
  :inherit 'eglot-trx-language-server
  ;; Cargo, build scripts and procedural macros.
  :capabilities '(subprocesses)
  :home "eglot-trx-rust-analyzer"
  ;; Not all of ~/.cargo: it can have credentials.
  :read '((env "RUSTUP_HOME" "~/.rustup")
          (env "CARGO_HOME" "~/.cargo"
               "bin" "registry" "git" "config" "config.toml"))
  ;; Cargo updates it when dependencies change.
  :write '((call eglot-trx-sandbox--cargo-lock))
  :environment '("RUSTUP_HOME" "CARGO_HOME" "RUSTUP_TOOLCHAIN" "RUSTFLAGS"
                 ;; Not in the project: it cannot be written, and what is
                 ;; built here must not be run outside of the sandbox.
                 "CARGO_TARGET_DIR={home}/target"
                 (offline "CARGO_NET_OFFLINE=true")))

(quicksand-define-profile 'eglot-trx-gopls
  :inherit 'eglot-trx-language-server
  ;; The go command.
  :capabilities '(subprocesses)
  :home "eglot-trx-gopls"
  :read '((program "go")
          (env "GOROOT" nil)
          (env "GOMODCACHE" nil)
          (env "GOPATH" "~/go" "pkg/mod")
          ;; Its environment, on GNU/Linux and macOS.
          "~/.config/go/env"
          "~/Library/Application Support/go/env")
  :environment '("GOROOT" "GOPATH" "GOMODCACHE" "GOFLAGS" "GOPRIVATE"
                 "GOTOOLCHAIN" "GOWORK" "GOOS" "GOARCH" "GOEXPERIMENT"
                 "CGO_ENABLED"
                 (offline "GOPROXY=off")))

(quicksand-define-profile 'eglot-trx-clangd
  :inherit 'eglot-trx-language-server
  :home "eglot-trx-clangd"
  ;; Its configuration, on GNU/Linux and macOS.
  :read '("~/.config/clangd" "~/Library/Preferences/clangd")
  ;; Its index.
  :write '((project ".cache/clangd")))

(quicksand-define-profile 'eglot-trx-python-server
  :inherit 'eglot-trx-language-server
  ;; Interpreters and virtual environments outside of the project.
  :read '((env "VIRTUAL_ENV" nil)
          (env "CONDA_PREFIX" nil)
          (env "PYENV_ROOT" "~/.pyenv" "versions")
          (env "WORKON_HOME" "~/.virtualenvs")
          ;; Packages of the user, on GNU/Linux and macOS.
          "~/.local/lib"
          "~/Library/Python"
          "~/.local/share/uv/python"
          "~/.local/share/virtualenvs"
          "~/.cache/pypoetry/virtualenvs")
  :environment '("VIRTUAL_ENV" "CONDA_PREFIX"))

(quicksand-define-profile 'eglot-trx-ty
  :inherit 'eglot-trx-python-server
  :home "eglot-trx-ty")

(quicksand-define-profile 'eglot-trx-zuban
  :inherit 'eglot-trx-python-server
  :home "eglot-trx-zuban")

(quicksand-define-profile 'eglot-trx-typescript
  :inherit 'eglot-trx-language-server
  ;; When installed by npm, tsc is a script for Node.js that runs the
  ;; actual program.
  :capabilities '(subprocesses jit)
  :home "eglot-trx-typescript"
  :read '((program "node")))

(defun eglot-trx-sandbox--jdtls-bundles (_project)
  "Return the plugins that `eglot-trx-jdtls-contact' has jdtls load."
  (and (fboundp 'eglot-trx-jdtls--bundles)
       (eglot-trx-jdtls--bundles)))

(quicksand-define-profile 'eglot-trx-jdtls
  :inherit 'eglot-trx-language-server
  ;; Java, Maven and Gradle.
  :capabilities '(subprocesses jit)
  ;; Gradle connects to its daemon.
  :network 'loopback
  :home "eglot-trx-jdtls"
  ;; Builds write into the project.
  :project 'write
  ;; Not all of ~/.m2: settings.xml can have credentials.
  :read '((env "JAVA_HOME" nil)
          (program "java")
          (program "python3")
          "~/.sdkman/candidates/java"
          "~/.jdks"
          "~/.m2/repository"
          "~/.m2/wrapper"
          (call eglot-trx-sandbox--jdtls-bundles))
  :write '((option "-data"))
  :environment '("JAVA_HOME"))

(quicksand-define-profile 'eglot-trx-stratalsp
  :inherit 'eglot-trx-language-server
  :home "eglot-trx-stratalsp")

;; Commands that Emacs runs besides servers, with their programs.

(quicksand-define-profile 'eglot-trx-go-doc
  ;; With its home, too, to share its caches.
  :inherit 'eglot-trx-gopls)

(quicksand-define-profile 'eglot-trx-stratalsp-dump
  ;; It only reads the file that is its argument.
  :inherit 'eglot-trx-stratalsp
  :project nil
  :home "eglot-trx-stratalsp-dump")

;;;; Eglot

(defun eglot-trx-sandbox-server-profile (command)
  "Return the name of the sandbox profile for the server run by COMMAND.
Return nil if `eglot-trx-sandbox-servers' does not have it."
  (cl-loop
   for (profile program . arguments) in eglot-trx-sandbox-servers
   for tail = (member-if
               (lambda (argument)
                 (string-match-p (concat "\\`\\(?:" program "\\)\\'")
                                 (file-name-nondirectory argument)))
               command)
   when (and tail (cl-subsetp arguments (cdr tail) :test #'equal))
   return profile))

(defun eglot-trx-sandbox--external-roots (project)
  "Return the external roots of PROJECT that are on this machine."
  (and project (cl-remove-if #'file-remote-p (project-external-roots project))))

(defun eglot-trx-sandbox-tool-command (profile command)
  "Return the command to run COMMAND by the sandbox profile PROFILE.
COMMAND, a list of strings, is one that Emacs runs in `default-directory',
besides language servers.  Return it as it is without
`eglot-trx-sandbox-mode', or if that directory is remote."
  (if (or (not eglot-trx-sandbox-mode)
          (file-remote-p default-directory)
          (eq 'none (quicksand-current-backend)))
      command
    (let* ((project (and (plist-get (quicksand-profile profile) :project)
                         (project-current)))
           (sandboxed
            (if (plist-get (quicksand-profile profile) :project)
                (quicksand-command
                 profile command
                 :project (if project (project-root project) default-directory)
                 :external (eglot-trx-sandbox--external-roots project)
                 :directory default-directory)
              (quicksand-command profile command))))
      (cons (propertize (car sandboxed) 'eglot-trx-sandbox (cons profile command))
            (cdr sandboxed)))))

(defvar eglot-trx-sandbox--project nil
  "The project that Eglot is starting a server for, or nil.")

(defun eglot-trx-sandbox--eglot-cmd (command)
  "Return the command for Eglot to run the language server COMMAND.
This is advice for the value of `eglot--cmd'."
  (let ((profile (and (not (file-remote-p default-directory))
                      (eglot-trx-sandbox-server-profile command))))
    (if (or (null profile) (eq 'none (quicksand-current-backend)))
        command
      ;; A server that is told about Emacs's process ends when that ends;
      ;; in the sandbox, it seems to have.  See the next function.
      (setq eglot-withhold-process-id t)
      (let ((sandboxed (quicksand-command
                        profile command
                        ;; Eglot runs servers in the project's root.
                        :project default-directory
                        :external
                        (eglot-trx-sandbox--external-roots
                         eglot-trx-sandbox--project))))
        ;; For `eglot-trx-server-command'.
        (cons (propertize (car sandboxed)
                          'eglot-trx-sandbox (cons profile command))
              (cdr sandboxed))))))

(defun eglot-trx-sandbox--eglot-connect (connect modes project &rest args)
  "Call CONNECT with MODES, PROJECT and ARGS, noting PROJECT.
Also confine changes of `eglot-withhold-process-id'.  This is advice for
`eglot--connect'."
  (let ((eglot-withhold-process-id eglot-withhold-process-id)
        (eglot-trx-sandbox--project project))
    (apply connect modes project args)))

;;;###autoload
(define-minor-mode eglot-trx-sandbox-mode
  "Global minor mode to run language servers in a sandbox.
`eglot-trx-sandbox-servers' has the servers and their profiles, and
\\[quicksand-describe-profile] shows what a profile allows.
\"go doc\" and the dumps of stratalsp are run in a sandbox, too, by the
profiles `eglot-trx-go-doc' and `eglot-trx-stratalsp-dump'.

This is for servers that Eglot starts from now on: use
\\[eglot-reconnect] to restart one.  If the sandbox does not work, they
do not start."
  :global t
  :group 'eglot-trx-sandbox
  (if eglot-trx-sandbox-mode
      (progn
        (advice-add 'eglot--cmd :filter-return #'eglot-trx-sandbox--eglot-cmd)
        (advice-add 'eglot--connect :around #'eglot-trx-sandbox--eglot-connect))
    (advice-remove 'eglot--cmd #'eglot-trx-sandbox--eglot-cmd)
    (advice-remove 'eglot--connect #'eglot-trx-sandbox--eglot-connect)))

(provide 'eglot-trx-sandbox-eglot)
;;; eglot-trx-sandbox-eglot.el ends here
