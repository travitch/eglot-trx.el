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
;; eglot-trx-sandbox-profile.el about profiles.  Other servers, those on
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
(require 'eglot-trx-sandbox-profile)

(declare-function eglot-trx-jdtls--bundles "eglot-trx-jdtls")

(defcustom eglot-trx-sandbox-servers
  '((rust-analyzer "rust-analyzer")
    (gopls "gopls")
    (clangd "clangd\\(?:-[0-9.]+\\)?")
    (ty "ty" "server")
    (zuban "zuban" "server")
    (typescript "tsc\\|tsgo" "--lsp")
    (jdtls "jdtls\\|org\\.eclipse\\.equinox\\.launcher.*\\.jar")
    (stratalsp "stratalsp"))
  "The language servers that `eglot-trx-sandbox-mode' runs in a sandbox.
Each element is (PROFILE PROGRAM ARGUMENT...): the name of a sandbox
profile, a regexp for the name of the server's program, without
directories, and arguments that follow it.  The first that matches
counts.  PROGRAM may be anywhere in the command, so that servers run by
other programs are not missed; those programs are in the sandbox, too.

Remove an element to run its server without a sandbox.  To change what a
server may do, see `eglot-trx-sandbox-profiles'."
  :type '(repeat (cons (symbol :tag "Profile")
                       (cons (regexp :tag "Program")
                             (repeat :tag "Arguments" string))))
  :group 'eglot-trx-sandbox
  :risky t)

;; Defined below.
(defvar eglot-trx-sandbox-mode)

;;;; Profiles

(defun eglot-trx-sandbox--cargo-lock (project)
  "Return the Cargo.lock of the directory PROJECT, a list, if it has crates.
Create it if needed: Cargo cannot, as it can only write the file."
  (when-let* ((project)
              ((file-exists-p (expand-file-name "Cargo.toml" project)))
              (file (eglot-trx-sandbox--project-path "Cargo.lock" project)))
    (unless (file-exists-p file)
      (write-region "" nil file nil 'silent nil 'excl))
    (list file)))

(eglot-trx-sandbox-define-profile 'rust-analyzer
  :inherit 'language-server
  ;; Cargo, build scripts and procedural macros.
  :capabilities '(subprocesses)
  :home "rust-analyzer"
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

(eglot-trx-sandbox-define-profile 'gopls
  :inherit 'language-server
  ;; The go command.
  :capabilities '(subprocesses)
  :home "gopls"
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

(eglot-trx-sandbox-define-profile 'clangd
  :inherit 'language-server
  :home "clangd"
  ;; Its configuration, on GNU/Linux and macOS.
  :read '("~/.config/clangd" "~/Library/Preferences/clangd")
  ;; Its index.
  :write '((project ".cache/clangd")))

(eglot-trx-sandbox-define-profile 'python-server
  :inherit 'language-server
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

(eglot-trx-sandbox-define-profile 'ty
  :inherit 'python-server
  :home "ty")

(eglot-trx-sandbox-define-profile 'zuban
  :inherit 'python-server
  :home "zuban")

(eglot-trx-sandbox-define-profile 'typescript
  :inherit 'language-server
  ;; When installed by npm, tsc is a script for Node.js that runs the
  ;; actual program.
  :capabilities '(subprocesses jit)
  :home "typescript"
  :read '((program "node")))

(defun eglot-trx-sandbox--jdtls-bundles (_project)
  "Return the plugins that `eglot-trx-jdtls-contact' has jdtls load."
  (and (fboundp 'eglot-trx-jdtls--bundles)
       (eglot-trx-jdtls--bundles)))

(eglot-trx-sandbox-define-profile 'jdtls
  :inherit 'language-server
  ;; Java, Maven and Gradle.
  :capabilities '(subprocesses jit)
  ;; Gradle connects to its daemon.
  :network 'loopback
  :home "jdtls"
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

(eglot-trx-sandbox-define-profile 'stratalsp
  :inherit 'language-server
  :home "stratalsp")

;; Commands that Emacs runs besides servers, with their programs.

(eglot-trx-sandbox-define-profile 'go-doc
  ;; With its home, too, to share its caches.
  :inherit 'gopls)

(eglot-trx-sandbox-define-profile 'stratalsp-dump
  ;; It only reads the file that is its argument.
  :inherit 'stratalsp
  :project nil
  :home "stratalsp-dump")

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
          (eq 'none (eglot-trx-sandbox--backend)))
      command
    (let* ((project (and (plist-get (eglot-trx-sandbox-profile profile) :project)
                         (project-current)))
           (sandboxed
            (if (plist-get (eglot-trx-sandbox-profile profile) :project)
                (eglot-trx-sandbox-command
                 profile command
                 :project (if project (project-root project) default-directory)
                 :external (eglot-trx-sandbox--external-roots project)
                 :directory default-directory)
              (eglot-trx-sandbox-command profile command))))
      (cons (propertize (car sandboxed) 'eglot-trx-sandbox (cons profile command))
            (cdr sandboxed)))))

(defvar eglot-trx-sandbox--project nil
  "The project that Eglot is starting a server for, or nil.")

(defun eglot-trx-sandbox--eglot-cmd (command)
  "Return the command for Eglot to run the language server COMMAND.
This is advice for the value of `eglot--cmd'."
  (let ((profile (and (not (file-remote-p default-directory))
                      (eglot-trx-sandbox-server-profile command))))
    (if (or (null profile) (eq 'none (eglot-trx-sandbox--backend)))
        command
      ;; A server that is told about Emacs's process ends when that ends;
      ;; in the sandbox, it seems to have.  See the next function.
      (setq eglot-withhold-process-id t)
      (let ((sandboxed (eglot-trx-sandbox-command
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
\\[eglot-trx-sandbox-describe-profile] shows what a profile allows.
\"go doc\" and the dumps of stratalsp are run in a sandbox, too, by the
profiles `go-doc' and `stratalsp-dump'.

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
