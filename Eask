;; -*- mode: eask; lexical-binding: t -*-

(package "eglot-trx"
         "0.1.0"
         "Unobtrusive extensions for Eglot")

(website-url "https://github.com/travitch/eglot-trx.el")
(keywords "tools" "languages")

(package-file "eglot-trx.el")

(files "eglot-trx*.el")

(script "test" "eask test ert test/*-test.el")
(script "test-integration" "eask test ert test/*-integration.el")

(source "gnu")
(source "melpa")

(load-paths "test")

(depends-on "emacs" "31.1")
(depends-on "eglot" "1.24")
;; Not in an archive yet: built from its GitHub repository.
(depends-on "quicksand" :repo "travitch/quicksand.el" :fetcher 'github)

(development
 (depends-on "package-lint"))
