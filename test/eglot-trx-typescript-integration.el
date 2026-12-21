;;; eglot-trx-typescript-integration.el --- Integration tests against TypeScript's native server  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the typescript extensions against the native language server
;; of TypeScript 7 (`tsc --lsp --stdio') in --batch, on a copy of
;; test/fixtures/ts-project.  tsc is looked up in $EGLOT_TRX_TSC, then
;; PATH.  Tests are skipped when it is not installed, when it is an
;; older, JavaScript tsc without a language server, or when the
;; TypeScript and TSX tree-sitter grammars are missing.
;;
;; Run with "make test-integration".

;;; Code:

(require 'ert)
(require 'eglot)
(require 'typescript-ts-mode)
(require 'eglot-trx)
(require 'eglot-trx-code-lens)
(require 'eglot-trx-typescript)
(require 'eglot-trx-docview)

(defconst eglot-trx-ts-itest--fixtures
  (expand-file-name "fixtures"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the fixture projects.")

;; Eask uses its own `user-emacs-directory', so look for the grammars
;; where Emacs installs them for the user too.
(dolist (dir '("~/.emacs.d/tree-sitter" "~/.config/emacs/tree-sitter"))
  (when (file-directory-p dir)
    (add-to-list 'treesit-extra-load-path (expand-file-name dir) t)))

(defun eglot-trx-ts-itest--tsc ()
  "Return the native tsc to test with, or skip the test."
  (let ((tsc (or (getenv "EGLOT_TRX_TSC") (executable-find "tsc")
                 (ert-skip "tsc not found"))))
    (unless (and (treesit-ready-p 'typescript t) (treesit-ready-p 'tsx t))
      (ert-skip "TypeScript or TSX tree-sitter grammar not installed"))
    ;; The native port is TypeScript 7; older tsc have no --lsp.
    (let ((version (car (ignore-errors (process-lines tsc "--version")))))
      (unless (and version
                   (string-match "\\([0-9]+\\)\\.[0-9]+" version)
                   (>= (string-to-number (match-string 1 version)) 7))
        (ert-skip (format "%s is not the native TypeScript (%s)" tsc version))))
    tsc))

(defun eglot-trx-ts-itest--wait (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((end (+ (float-time) (or timeout 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (funcall pred)))

(defconst eglot-trx-ts-itest--extensions
  '(code-lens typescript/auto-close-tags typescript/code-lens
              typescript/format-settings typescript/inlay-hints
              typescript/project-info typescript/semantic-tokens
              typescript/source-actions typescript/source-definition)
  "The extensions enabled in the tests, sorted.")

(defun eglot-trx-ts-itest--visit (dir file)
  "Visit FILE of DIR in its tree-sitter mode, managed by the server.
Return its buffer."
  (with-current-buffer (find-file-noselect (expand-file-name file dir))
    (if (string-suffix-p ".tsx" file) (tsx-ts-mode) (typescript-ts-mode))
    (should (eglot-trx-ts-itest--wait #'eglot-managed-p 30))
    (current-buffer)))

(defmacro eglot-trx-ts-itest--with-project (dir &rest body)
  "Run BODY with DIR bound to a copy of the fixture, the server managing it.
BODY runs in the src/main.ts buffer.  Afterwards shut down servers,
kill buffers in the copy and delete it."
  (declare (indent 1) (debug t))
  `(let* ((tsc (eglot-trx-ts-itest--tsc))
          (,dir (file-name-as-directory
                 (file-truename (make-temp-file "eglot-trx-ts-itest" t))))
          (project-vc-extra-root-markers '("tsconfig.json"))
          (eglot-server-programs
           `((((typescript-ts-mode :language-id "typescript")
               (tsx-ts-mode :language-id "typescriptreact"))
              . (,tsc "--lsp" "--stdio"))))
          (eglot-autoshutdown nil)
          (eglot-workspace-configuration nil)
          (eglot-confirm-server-edits nil)
          (eglot-trx-extensions nil)
          (eglot-trx-typescript-source-actions-on-save nil)
          (typescript-ts-mode-indent-offset 2)
          (indent-tabs-mode nil)
          (was-on eglot-trx-mode))
     (copy-directory (expand-file-name "ts-project"
                                       eglot-trx-ts-itest--fixtures)
                     ,dir nil nil t)
     (apply #'eglot-trx-enable 'typescript-ts-base-mode
            eglot-trx-ts-itest--extensions)
     (unwind-protect
         (with-current-buffer (find-file-noselect
                               (expand-file-name "src/main.ts" ,dir))
           (typescript-ts-mode)
           (setq-local tab-width 8)
           (apply #'eglot (eglot--guess-contact))
           (should (eglot-trx-ts-itest--wait #'eglot-managed-p 30))
           ,@body)
       (dolist (b (buffer-list))
         (when-let* ((f (buffer-file-name b)))
           (when (string-prefix-p ,dir (file-truename f))
             (with-current-buffer b
               ;; Only once: shutting down a server that exited
               ;; waits forever.  tsc 7.1.2 also crashes when it gets
               ;; a request (from a timer, say) after the shutdown
               ;; request, which can leave that request unanswered.
               (when-let* ((s (eglot-current-server))
                           ((jsonrpc-running-p s)))
                 (with-timeout (10)
                   (ignore-errors (eglot-shutdown s nil 5))))
               (set-buffer-modified-p nil))
             (kill-buffer b))))
       (eglot-trx-mode (if was-on 1 -1))
       (delete-directory ,dir t))))

(defun eglot-trx-ts-itest--goto (string)
  "Move point to the start of the first occurrence of STRING."
  (goto-char (point-min))
  (search-forward string)
  (goto-char (match-beginning 0)))

(defun eglot-trx-ts-itest--imports ()
  "Return the import lines of the current buffer, as one string."
  (save-excursion
    (goto-char (point-min))
    (while (looking-at-p "import ") (forward-line 1))
    (buffer-substring-no-properties (point-min) (point))))

(ert-deftest eglot-trx-ts-itest-activation ()
  (eglot-trx-ts-itest--with-project _dir
    (let ((server (eglot-current-server)))
      (should (equal (eglot-trx-server-name server) "typescript"))
      (should (equal (sort (copy-sequence eglot-trx--active))
                     eglot-trx-ts-itest--extensions))
      (should (equal (plist-get (eglot-initialization-options server)
                                :codeLensShowLocationsCommandName)
                     "eglot-trx.typescript.showLocations"))
      ;; The server only uses the token modifiers the client knows.
      (should (seq-contains-p (eglot-trx-server-capable
                               server :semanticTokensProvider :legend
                               :tokenModifiers)
                              "local"))
      (let ((conf (eglot--workspace-configuration-plist server)))
        (should (equal (plist-get conf :editor)
                       '(:tabSize 2 :insertSpaces t)))
        (should (eq t (thread-first conf
                                    (plist-get :js/ts)
                                    (plist-get :referencesCodeLens)
                                    (plist-get :enabled))))))))

;;;; Source actions

(ert-deftest eglot-trx-ts-itest-source-actions ()
  (eglot-trx-ts-itest--with-project dir
    (eglot-trx-typescript-sort-imports)
    (should (equal (eglot-trx-ts-itest--imports)
                   "import { greet } from \"greet\";
import { Square, describe, total } from \"./shapes.js\";\n"))
    (eglot-trx-typescript-remove-unused-imports)
    (should (equal (eglot-trx-ts-itest--imports)
                   "import { greet } from \"greet\";
import { Square, total } from \"./shapes.js\";\n"))
    ;; Nothing left to do: the server sends an empty edit.
    (eglot-trx-typescript-organize-imports)
    (should (equal (eglot-trx-ts-itest--imports)
                   "import { greet } from \"greet\";
import { Square, total } from \"./shapes.js\";\n"))
    ;; Fix all adds missing imports and members, indented like the
    ;; buffer (typescript/format-settings), not by the server's default
    ;; of 4.
    (with-current-buffer (eglot-trx-ts-itest--visit dir "src/fixme.ts")
      (eglot-trx-typescript-fix-all)
      (should (string-match-p "^import { total, type Shape } from"
                              (buffer-string)))
      (should (string-search "implements Shape {
  area(): number {
    throw new Error(\"Method not implemented.\");
  }
}"
                             (buffer-string))))))

(ert-deftest eglot-trx-ts-itest-source-actions-on-save ()
  (eglot-trx-ts-itest--with-project dir
    (let ((eglot-trx-typescript-source-actions-on-save '(organize-imports)))
      (goto-char (point-max))
      (insert "\n// Edited.\n")
      (save-buffer))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "src/main.ts" dir))
      (should (equal (eglot-trx-ts-itest--imports)
                     "import { greet } from \"greet\";
import { Square, total } from \"./shapes.js\";\n")))))

;;;; Navigation

(ert-deftest eglot-trx-ts-itest-source-definition ()
  (eglot-trx-ts-itest--with-project dir
    (save-window-excursion
      (eglot-trx-ts-itest--goto "greet(\"world\")")
      (eglot-trx-typescript-find-source-definition)
      ;; The implementation, not index.d.ts.
      (should (equal buffer-file-name
                     (expand-file-name "node_modules/greet/index.js" dir)))
      (should (looking-at-p "greet(name)")))))

(ert-deftest eglot-trx-ts-itest-project-info ()
  (eglot-trx-ts-itest--with-project dir
    (save-window-excursion
      (eglot-trx-typescript-visit-tsconfig)
      (should (equal buffer-file-name (expand-file-name "tsconfig.json" dir))))
    ;; A file the tsconfig does not include is in an inferred project.
    (with-temp-file (expand-file-name "scratch.ts" dir)
      (insert "export const s = 1;\n"))
    (with-current-buffer (eglot-trx-ts-itest--visit dir "scratch.ts")
      (should-error (eglot-trx-typescript-visit-tsconfig) :type 'user-error))))

;;;; Code lenses

(defun eglot-trx-ts-itest--lens-titles (string)
  "Return the code lens titles shown on the line containing STRING."
  (eglot-trx-ts-itest--goto string)
  (mapcar (lambda (l) (plist-get (plist-get l :command) :title))
          (eglot-trx-code-lens--on-line)))

(ert-deftest eglot-trx-ts-itest-code-lens ()
  (eglot-trx-ts-itest--with-project dir
    (with-current-buffer (eglot-trx-ts-itest--visit dir "src/shapes.ts")
      ;; Lenses arrive unresolved, then are resolved.  Imports are not
      ;; counted as references; fixme.ts has the second implementation.
      (should (eglot-trx-ts-itest--wait
               (lambda ()
                 (equal (eglot-trx-ts-itest--lens-titles "export interface Shape")
                        '("4 references" "2 implementations")))
               30))
      (should (eglot-trx-ts-itest--wait
               (lambda ()
                 (equal (eglot-trx-ts-itest--lens-titles "export function total")
                        '("1 reference")))
               30))
      ;; The lens's command, which eglot-trx implements: one
      ;; reference, so go there.
      (save-window-excursion
        (eglot-trx-ts-itest--goto "export function total")
        (eglot-trx-code-lens-execute)
        (should (equal buffer-file-name (expand-file-name "src/main.ts" dir)))
        (should (looking-at-p "total(\\[new Square")))
      ;; Turning reference lenses off updates the server, which has the
      ;; lenses requested again.
      (setopt eglot-trx-typescript-references-code-lens nil)
      (unwind-protect
          (should (eglot-trx-ts-itest--wait
                   (lambda ()
                     (equal (eglot-trx-ts-itest--lens-titles
                             "export interface Shape")
                            '("2 implementations")))
                   30))
        (setopt eglot-trx-typescript-references-code-lens t)))))

;;;; Inlay hints and formatting

(ert-deftest eglot-trx-ts-itest-inlay-hints ()
  (eglot-trx-ts-itest--with-project _dir
    (let* ((hints (eglot--request (eglot-current-server) :textDocument/inlayHint
                                  `(:textDocument ,(eglot--TextDocumentIdentifier)
                                    :range ,(eglot-region-range (point-min)
                                                                (point-max)))))
           (labels (mapcar (lambda (h)
                             (let ((label (plist-get h :label)))
                               (if (stringp label) label
                                 (mapconcat (lambda (p) (plist-get p :value))
                                            label))))
                           hints)))
      ;; The type of `count', the name of greet's parameter.
      (should (member ": number" labels))
      (should (member "name:" labels)))))

(ert-deftest eglot-trx-ts-itest-format ()
  "Formatting indents by the mode's offset, not by `tab-width'."
  (eglot-trx-ts-itest--with-project dir
    (with-current-buffer (eglot-trx-ts-itest--visit dir "src/format.ts")
      (setq-local tab-width 8)
      (eglot-format-buffer)
      (should (equal (buffer-string)
                     "export function badlyFormatted(x: number) {
  if (x > 1) {
    return x;
  }
  return 0;
}
")))))

;;;; JSX

(ert-deftest eglot-trx-ts-itest-auto-close-tags ()
  (eglot-trx-ts-itest--with-project dir
    (with-current-buffer (eglot-trx-ts-itest--visit dir "src/view.tsx")
      (eglot-trx-ts-itest--goto "</div>")
      (insert "<span")
      (let ((last-command-event ?>))
        (self-insert-command 1))
      (should (eglot-trx-ts-itest--wait
               (lambda () (string-search "<div><span></span></div>"
                                         (buffer-string)))
               10))
      ;; Point is between the tags.
      (should (looking-at-p "</span>")))))

;;;; Documentation view

(defun eglot-trx-ts-itest--subject (string)
  "Return the documentation view's subject at the first STRING."
  (eglot-trx-ts-itest--goto string)
  (let ((result 'pending))
    (eglot-trx-docview--resolve-subject (lambda (s) (setq result s)))
    (should (eglot-trx-ts-itest--wait (lambda () (not (eq result 'pending)))
                                      30))
    result))

(defun eglot-trx-ts-itest--npm (subject)
  "Return the `npm' section for SUBJECT, offline, as plain text."
  (let ((eglot-trx-docview-network nil)
        (result nil))
    (eglot-trx-docview-javascript--npm-request
     subject (lambda (status payload) (setq result (cons status payload))))
    (should (eq (car result) 'ok))
    (and (cdr result)
         (substring-no-properties
          (eglot-trx-docview-javascript--npm-render (cdr result))))))

(ert-deftest eglot-trx-ts-itest-docview-subject ()
  "Subjects of JavaScript names: packages, Node.js modules, built-ins."
  (eglot-trx-ts-itest--with-project dir
    (with-current-buffer (eglot-trx-ts-itest--visit dir "src/docs.ts")
      (let ((s (eglot-trx-ts-itest--subject "greet(\"b\")")))
        (should (equal (plist-get s :npm-package) "greet"))
        (should (equal (plist-get s :npm-package-version) "1.0.0"))
        (should (equal (plist-get s :npm-package-directory)
                       (expand-file-name "node_modules/greet" dir)))
        (should (equal (car (plist-get s :names)) "greet.greet"))
        (should (string-prefix-p
                 "greet 1.0.0 — Greets people
npm · Homepage · Repository  (MIT, installed)

"
                 (eglot-trx-ts-itest--npm s)))
        (should (string-search "Greets people by" (eglot-trx-ts-itest--npm s))))
      ;; A scoped package, imported under another name.
      (let ((s (eglot-trx-ts-itest--subject "loud(\"a\")")))
        (should (equal (plist-get s :npm-package) "@scope/util"))
        (should (equal (plist-get s :npm-package-version) "2.3.4"))
        (should (equal (plist-get s :names) '("@scope/util.shout" "loud")))
        (should (string-prefix-p "@scope/util 2.3.4 — Scoped utilities"
                                 (eglot-trx-ts-itest--npm s))))
      ;; Declared by @types/legacy: the server's source definition finds
      ;; the package.
      (let ((s (eglot-trx-ts-itest--subject "old()")))
        (should (equal (plist-get s :npm-types-package) "@types/legacy"))
        (should (equal (plist-get s :npm-package) "legacy"))
        (should (equal (plist-get s :npm-package-version) "0.3.0"))
        (should (string-prefix-p
                 "legacy 0.3.0 — An old package without declarations"
                 (eglot-trx-ts-itest--npm s))))
      ;; Node.js, declared by @types/node.
      (let ((s (eglot-trx-ts-itest--subject "readFileSync(")))
        (should (equal (plist-get s :node-module) "fs"))
        (should (equal (plist-get s :node-path) "readFileSync"))
        (should (equal (plist-get s :node-version) "22"))
        (should-not (plist-get s :npm-package))
        (should (equal (car (plist-get s :names)) "fs.readFileSync")))
      ;; Built-ins, from TypeScript's lib files.
      (let ((s (eglot-trx-ts-itest--subject "map((w)")))
        (should (equal (plist-get (plist-get s :js-builtin) :qualified)
                       "Array.prototype.map"))
        (should (equal (eglot-trx-docview-javascript-mdn-url
                        (plist-get s :js-builtin))
                       (concat "https://developer.mozilla.org/en-US/docs/Web/"
                               "JavaScript/Reference/Global_Objects/Array/map/"
                               "index.json")))
        (should-not (plist-get s :npm-package)))
      (let ((s (eglot-trx-ts-itest--subject "querySelector(")))
        (should (equal (plist-get (plist-get s :js-builtin) :qualified)
                       "Document.querySelector"))
        (should (eq (plist-get (plist-get s :js-builtin) :kind) 'dom))))))

(provide 'eglot-trx-typescript-integration)
;;; eglot-trx-typescript-integration.el ends here
