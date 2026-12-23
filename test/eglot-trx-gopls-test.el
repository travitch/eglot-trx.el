;;; eglot-trx-gopls-test.el --- Unit tests for the gopls extensions  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of eglot-trx-gopls that need no language server: building go
;; test commands, the workspace configuration, and the dialogs of
;; gopls's interactive commands, with Eglot's requests mocked out.

;;; Code:

(require 'ert)
(require 'eglot-trx)
(require 'eglot-trx-gopls)

;;;; Tests

(ert-deftest eglot-trx-gopls-test-test-command ()
  "go test runs exactly the named tests and benchmarks."
  (let ((eglot-trx-gopls-go-program "go"))
    (should (equal (eglot-trx-gopls-test-command nil) "go test ."))
    (should (equal (eglot-trx-gopls-test-command nil '("-v"))
                   "go test -v ."))
    (should (equal (eglot-trx-gopls-test-command '("TestA"))
                   (concat "go test -run "
                           (shell-quote-argument "^(TestA)$") " .")))
    (should (equal (eglot-trx-gopls-test-command '("TestA" "ExampleB"))
                   (concat "go test -run "
                           (shell-quote-argument "^(TestA|ExampleB)$") " .")))
    ;; Benchmarks only: no tests.
    (should (equal (eglot-trx-gopls-test-command '("BenchmarkC"))
                   (concat "go test -run " (shell-quote-argument "^$")
                           " -bench " (shell-quote-argument "^(BenchmarkC)$")
                           " .")))
    (should (equal (eglot-trx-gopls-test-command '("TestA" "BenchmarkC"))
                   (concat "go test -run " (shell-quote-argument "^(TestA)$")
                           " -bench " (shell-quote-argument "^(BenchmarkC)$")
                           " .")))))

(ert-deftest eglot-trx-gopls-test-test-names ()
  "The functions go test runs: TestXxx where Xxx is not lowercase."
  (let ((case-fold-search nil))
    (dolist (name '("Test" "TestGreet" "Test_x" "Test2" "BenchmarkX" "FuzzY"
                    "Example" "ExamplePerson_Greet"))
      (should (string-match-p eglot-trx-gopls--test-name-regexp name)))
    (dolist (name '("Testing" "testGreet" "Benchmarks" "helper" "Examples"))
      (should-not (string-match-p eglot-trx-gopls--test-name-regexp name)))))

(ert-deftest eglot-trx-gopls-test-run-tests-lens ()
  "The \"run test\" lenses run go test with `compile', or let gopls do."
  (let ((ran nil) (sent nil)
        (args '((:URI "file:///w/m/x_test.go" :Tests ["TestA"]
                      :Benchmarks nil)
                (:source "codelens"))))
    (cl-letf (((symbol-function 'compilation-start)
               (lambda (command &rest _) (push (cons command default-directory)
                                               ran)))
              ((symbol-function 'jsonrpc-async-request)
               (lambda (server method params &rest _)
                 (push (list server method params) sent))))
      (eglot-trx-gopls--run-tests-command 'server args)
      (should (equal ran (list (cons (eglot-trx-gopls-test-command '("TestA"))
                                     "/w/m/"))))
      (should-not sent)
      (let ((eglot-trx-gopls-run-tests-with-compile nil))
        (eglot-trx-gopls--run-tests-command 'server args))
      (should (equal sent `((server :workspace/executeCommand
                             (:command "gopls.run_tests"
                              :arguments ,(vconcat args))))))
      (should (= 1 (length ran))))))

;;;; Configuration

(ert-deftest eglot-trx-gopls-test-configuration ()
  "Inlay hints and code lenses are workspace settings of gopls."
  (let ((eglot-trx-gopls-inlay-hints '(parameter-names ignored-error)))
    (let ((hints (plist-get (plist-get (eglot-trx-gopls--inlay-hints-configuration
                                        nil)
                                       :gopls)
                            :hints)))
      (should (eq (plist-get hints :parameterNames) t))
      (should (eq (plist-get hints :ignoredError) t))
      (should (eq (plist-get hints :constantValues) :json-false))
      (should (= (length hints) (* 2 (length eglot-trx-gopls--hint-names))))))
  (let ((eglot-trx-gopls-code-lenses '((test . t) (tidy . nil))))
    (should (equal (eglot-trx-gopls--code-lens-configuration nil)
                   '(:gopls (:codelenses (:test t :tidy :json-false))))))
  (let ((eglot-trx-gopls-code-lenses nil))
    (should-not (eglot-trx-gopls--code-lens-configuration nil))))

(ert-deftest eglot-trx-gopls-test-semantic-token-names ()
  "The modifiers named like Eglot's token types are left out."
  (dolist (name '("string" "number" "interface" "struct"))
    (should-not (assoc name eglot-trx-gopls--token-modifiers)))
  (dolist (name '("format" "shadowing" "pointer"))
    (should (assoc name eglot-trx-gopls--token-modifiers))))

;;;; New files

(ert-deftest eglot-trx-gopls-test-new-file-p ()
  (let ((dir (make-temp-file "eglot-trx-gopls-test" t)))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name (expand-file-name "new.go" dir))
          (should (eglot-trx-gopls--new-file-p))
          ;; Empty on disk too.
          (write-region "" nil buffer-file-name nil 'silent)
          (should (eglot-trx-gopls--new-file-p))
          (write-region "package x\n" nil buffer-file-name nil 'silent)
          (should-not (eglot-trx-gopls--new-file-p))
          (setq buffer-file-name (expand-file-name "new2.go" dir))
          (insert "package x\n")
          (should-not (eglot-trx-gopls--new-file-p))
          (erase-buffer)
          (setq buffer-file-name (expand-file-name "notes.txt" dir))
          (should-not (eglot-trx-gopls--new-file-p))
          (setq buffer-file-name nil))
      (delete-directory dir t))))

;;;; Dialogs

(ert-deftest eglot-trx-gopls-test-field-prompt ()
  (should (equal (eglot-trx-gopls--field-prompt
                  '(:id "x" :description "tags to add") "json")
                 "Tags to add (default json): "))
  (should (equal (eglot-trx-gopls--field-prompt
                  '(:id "x" :description "tags to add" :error "bad tag") nil)
                 "Tags to add [bad tag]: "))
  (should (equal (eglot-trx-gopls--field-prompt '(:id "file" :description "")
                                                "")
                 ": ")))

(defmacro eglot-trx-gopls-test--answering (answers &rest body)
  "Run BODY, the minibuffer answering ANSWERS in turn.
ANSWERS is a list of (FUNCTION . VALUE): each call of one of the
reading functions pops the next answer, which must be for it, and
appends its prompt to the list `prompts', which BODY can read."
  (declare (indent 1) (debug t))
  `(let ((queue ,answers) (prompts nil))
     (cl-flet ((answer (fn prompt)
                 (setq prompts (append prompts (list prompt)))
                 (let ((next (pop queue)))
                   (should (eq (car next) fn))
                   (cdr next))))
       (cl-letf (((symbol-function 'read-string)
                  (lambda (prompt &rest _) (answer 'read-string prompt)))
                 ((symbol-function 'completing-read)
                  (lambda (prompt &rest _) (answer 'completing-read prompt)))
                 ((symbol-function 'completing-read-multiple)
                  (lambda (prompt &rest _) (answer 'completing-read-multiple
                                                   prompt)))
                 ((symbol-function 'y-or-n-p)
                  (lambda (prompt &rest _) (answer 'y-or-n-p prompt)))
                 ((symbol-function 'read-number)
                  (lambda (prompt &rest _) (answer 'read-number prompt)))
                 ((symbol-function 'read-file-name)
                  (lambda (prompt &rest _) (answer 'read-file-name prompt))))
         ,@body
         (should-not queue)))))

(ert-deftest eglot-trx-gopls-test-ask-form ()
  "Each kind of field is read its own way, and answered in JSON."
  (eglot-trx-gopls-test--answering
      '((read-string . "json,xml")
        (completing-read . "snake_case")
        (y-or-n-p . nil)
        (read-number . 3)
        (read-file-name . "/w/m/dest.go")
        (completing-read-multiple . ("a" "c"))
        (read-string . "1, 2")
        (read-string . ""))
    (should
     (equal
      (eglot-trx-gopls--ask-form
       'server
       [(:id "tags" :description "tags" :type (:kind "string") :required t
             :default "json")
        (:id "transform" :description "transform" :required t
             :type (:kind "enum"
                          :entries [(:value "camelcase" :description "camelCase")
                                    (:value "snakecase"
                                            :description "snake_case")]))
        (:id "overwrite" :description "overwrite" :type (:kind "bool"))
        (:id "n" :description "how many" :type (:kind "number"))
        (:id "file" :description "destination" :type (:kind "file"
                                                            :filters ["go"]))
        (:id "letters" :description "letters"
             :type (:kind "list"
                          :elementType (:kind "enum"
                                              :entries [(:value "a") (:value "b")
                                                        (:value "c")])))
        (:id "numbers" :description "numbers"
             :type (:kind "list" :elementType (:kind "number")))
        ;; Optional and not answered: left out.
        (:id "comment" :description "comment" :type (:kind "string"))]
       nil)
      [(:id "tags" :value "json,xml")
       (:id "transform" :value "snakecase")
       (:id "overwrite" :value :json-false)
       (:id "n" :value 3)
       (:id "file" :value "file:///w/m/dest.go")
       (:id "letters" :value ["a" "c"])
       (:id "numbers" :value [1 2])]))
    (should (equal (car prompts) "Tags (default json): "))))

(ert-deftest eglot-trx-gopls-test-ask-form-previous ()
  "Previous answers are the defaults; errors are shown."
  (let (default)
    (cl-letf (((symbol-function 'read-string)
               (lambda (prompt _initial _history def &rest _)
                 (should (equal prompt "Tags [illegal tag] (default j son): "))
                 (setq default def)
                 "json")))
      (should (equal (eglot-trx-gopls--ask-form
                      'server
                      [(:id "tags" :description "tags" :required t
                            :type (:kind "string") :error "illegal tag"
                            :default "json")]
                      '((:id "tags" :value "j son")))
                     [(:id "tags" :value "json")])))
    (should (equal default "j son"))))

(ert-deftest eglot-trx-gopls-test-resolve-command ()
  "The dialog goes on until gopls has no more questions."
  (let* ((field '(:id "tags" :description "tags" :required t
                      :type (:kind "string")))
         (replies
          `((:command "gopls.modify_tags" :arguments [(:x 1)]
                      :formFields [,field])
            (:command "gopls.modify_tags" :arguments [(:x 1)]
                      :formFields [,(append field '(:error "illegal"))]
                      :formAnswers [(:id "tags" :value "a b")])
            (:command "gopls.modify_tags" :arguments [(:x 1)]
                      :formAnswers [(:id "tags" :value "json")])))
         (requests nil))
    (cl-letf (((symbol-function 'eglot--request)
               (lambda (_server method params &rest _)
                 (should (eq method :command/resolve))
                 (push params requests)
                 (pop replies))))
      (eglot-trx-gopls-test--answering '((read-string . "a b")
                                         (read-string . "json"))
        (should (equal (eglot-trx-gopls--resolve-command
                        'server '(:command "gopls.modify_tags"
                                           :arguments [(:x 1)]))
                       '(:command "gopls.modify_tags" :arguments [(:x 1)]
                                  :formAnswers [(:id "tags" :value "json")])))
        (should (string-search "[illegal]" (cadr prompts)))))
    (should (equal (mapcar (lambda (r) (plist-get r :formAnswers))
                           (reverse requests))
                   '(nil [(:id "tags" :value "a b")]
                         [(:id "tags" :value "json")])))))

(ert-deftest eglot-trx-gopls-test-dialog-command ()
  "Without dialogs, the command runs as it is."
  (let ((sent nil))
    (cl-letf (((symbol-function 'eglot--request)
               (lambda (_server method params &rest _)
                 (push (cons method params) sent)
                 nil))
              ((symbol-function 'eglot-trx-server-capable) #'ignore))
      (funcall (eglot-trx-gopls--dialog-command "gopls.modify_tags")
               'server '((:Modification "add")))
      (should (equal sent '((:workspace/executeCommand
                             :command "gopls.modify_tags"
                             :arguments [(:Modification "add")])))))))

(ert-deftest eglot-trx-gopls-test-enum-table ()
  "Lazy enums are queried as typed, in Eglot's completion category."
  (let ((queries nil))
    (cl-letf (((symbol-function 'eglot--request)
               (lambda (_server method params &rest _)
                 (should (eq method :interactive/listEnum))
                 (push (plist-get params :query) queries)
                 (should (equal (plist-get params :config) '(:kinds [11])))
                 [(:value "fmt.Stringer" :description "[Interface] fmt.Stringer")
                  (:value "io.StringWriter")])))
      (let ((table (eglot-trx-gopls--enum-table
                    'server '(:kind "lazyEnum" :source "workspaceSymbol"
                                    :config (:kinds [11])))))
        (should (equal (all-completions "Str" table)
                       '("fmt.Stringer" "io.StringWriter")))
        ;; Cached per query.
        (all-completions "Str" table)
        (should (equal queries '("Str")))
        (should (eq (completion-metadata-get (completion-metadata "" table nil)
                                             'category)
                    'eglot-capf))
        (should (equal (eglot-trx-gopls--enum-annotation
                        (car (all-completions "Str" table)))
                       (concat "  " (propertize "[Interface] fmt.Stringer"
                                                'face 'completions-annotations))))))))

(ert-deftest eglot-trx-gopls-test-enum-table-canceled ()
  "Lazy enum queries stop on input, and canceled ones are not remembered."
  (let ((queries nil) (canceled t))
    (cl-letf (((symbol-function 'eglot--request)
               (lambda (_server _method params &rest args)
                 (push (plist-get params :query) queries)
                 (should (plist-get args :cancel-on-input))
                 (if canceled
                     (plist-get args :cancel-on-input-retval)
                   [(:value "fmt.Stringer")]))))
      (let ((table (eglot-trx-gopls--enum-table
                    'server '(:kind "lazyEnum" :source "workspaceSymbol"))))
        (should-not (all-completions "Str" table))
        (setq canceled nil)
        (should (equal (all-completions "Str" table) '("fmt.Stringer")))
        (all-completions "Str" table)
        (should (equal queries '("Str" "Str")))))))

(provide 'eglot-trx-gopls-test)
;;; eglot-trx-gopls-test.el ends here
