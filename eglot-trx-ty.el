;;; eglot-trx-ty.el --- eglot-trx extensions for the ty language server  -*- lexical-binding: t; -*-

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

;; Extensions specific to ty, the Python type checker and language
;; server (https://github.com/astral-sh/ty).  This file is loaded
;; automatically when a `ty/...' extension is enabled.
;;
;; `ty/semantic-tokens' teaches Eglot ty's non-standard semantic token
;; types and modifiers (selfParameter, clsParameter, builtinConstant,
;; escapeSequence) so they are fontified, with faces you can
;; customize.
;;
;; `ty/workspace-diagnostics' starts ty in workspace diagnostic mode,
;; which the generic `workspace-diagnostics' extension needs: by
;; default ty only checks open files and never answers
;; workspace/diagnostic.  The server must be restarted for this to
;; take effect.
;;
;; `ty/debug-info' provides `eglot-trx-ty-debug-info', which shows
;; ty's own description of its configuration and state.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'eglot-trx)

;;;; ty/semantic-tokens

(defface eglot-trx-ty-self-parameter
  '((t (:inherit font-lock-builtin-face)))
  "Face for the `self' parameter of methods (ty semantic tokens)."
  :group 'eglot-trx)

(defface eglot-trx-ty-cls-parameter
  '((t (:inherit font-lock-builtin-face)))
  "Face for the `cls' parameter of class methods (ty semantic tokens)."
  :group 'eglot-trx)

(defface eglot-trx-ty-builtin-constant
  '((t (:inherit font-lock-constant-face)))
  "Face for built-in constants such as None and True (ty semantic tokens)."
  :group 'eglot-trx)

(defface eglot-trx-ty-escape-sequence
  '((t (:inherit font-lock-escape-face)))
  "Face for escape sequences in strings (ty semantic tokens)."
  :group 'eglot-trx)

(defconst eglot-trx-ty--token-types
  '(("selfParameter" . eglot-trx-ty-self-parameter)
    ("clsParameter" . eglot-trx-ty-cls-parameter)
    ("builtinConstant" . eglot-trx-ty-builtin-constant))
  "Semantic token types of ty unknown to Eglot, with their faces.")

(defconst eglot-trx-ty--token-modifiers
  '(("escapeSequence" . eglot-trx-ty-escape-sequence))
  "Semantic token modifiers of ty unknown to Eglot, with their faces.")

(defvar eglot-trx-ty--added nil
  "Alist of (VARIABLE . VALUES) added by `eglot-trx-ty--semtok-setup'.")

(defun eglot-trx-ty--semtok-setup ()
  "Add ty's token types and modifiers to Eglot's lists."
  (pcase-dolist (`(,var . ,vals)
                 `((eglot-semantic-token-types . ,eglot-trx-ty--token-types)
                   (eglot-semantic-token-modifiers
                    . ,eglot-trx-ty--token-modifiers)))
    (pcase-dolist (`(,v . ,face) vals)
      ;; Eglot paints a token named NAME with face `eglot-semantic-NAME'.
      (put (intern (concat "eglot-semantic-" v)) 'face-alias face)
      (unless (member v (symbol-value var))
        (set var (append (symbol-value var) (list v)))
        (push v (alist-get var eglot-trx-ty--added))))))

(defun eglot-trx-ty--semtok-teardown ()
  "Undo `eglot-trx-ty--semtok-setup'."
  (pcase-dolist (`(,var . ,vals) eglot-trx-ty--added)
    (set var (cl-set-difference (symbol-value var) vals :test #'equal)))
  (setq eglot-trx-ty--added nil))

(defun eglot-trx-ty--semtok-enable ()
  "Refontify, discarding token decodings cached before setup."
  (when-let* ((server (eglot-current-server)))
    (clrhash (slot-value server 'semtok-cache)))
  (when (bound-and-true-p eglot-semantic-tokens-mode)
    (font-lock-flush)))

(eglot-trx-define-extension ty/semantic-tokens
  "Fontify ty's extra semantic token types (self, cls, builtins...)."
  :servers '("ty")
  :capability '(:semanticTokensProvider)
  :setup #'eglot-trx-ty--semtok-setup
  :teardown #'eglot-trx-ty--semtok-teardown
  :enable #'eglot-trx-ty--semtok-enable)

;;;; ty/workspace-diagnostics

(defun eglot-trx-ty--workspace-init-options (server)
  "Ask ty (if SERVER is ty) to check every file in the workspace."
  (when (eglot-trx-server-command-p server "ty")
    '(:diagnosticMode "workspace")))

(eglot-trx-define-extension ty/workspace-diagnostics
  "Start ty with diagnosticMode \"workspace\" (for `workspace-diagnostics')."
  :servers '("ty")
  :init-options #'eglot-trx-ty--workspace-init-options)

;;;; ty/debug-info

(defun eglot-trx-ty-debug-info ()
  "Show ty's debug information (settings, workspaces, open files)."
  (interactive)
  (eglot-trx-require-active 'ty/debug-info)
  (let ((info (eglot--request (eglot-current-server)
                              :workspace/executeCommand
                              '(:command "ty.printDebugInformation"
                                :arguments []))))
    (with-help-window "*ty debug info*"
      (princ info))))

(eglot-trx-define-extension ty/debug-info
  "Command `eglot-trx-ty-debug-info' showing ty's internal state."
  :servers '("ty")
  :capability '(:executeCommandProvider))

(provide 'eglot-trx-ty)
;;; eglot-trx-ty.el ends here
