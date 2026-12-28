;;; init.el --- initialize all modules -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Modular configuration using built-in package.el and use-package.
;;
;;; Code:

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

;; Trust elisp files inside this configuration directory.
(add-to-list 'trusted-content
             (file-name-as-directory
              (abbreviate-file-name
               (file-truename user-emacs-directory))))

;; Keep Customize writes out of `init.el', and load them before packages run.
(setq custom-file (expand-file-name "etc/custom.el" user-emacs-directory))
(load custom-file 'noerror 'nomessage)

;; Package management (built-in package.el + use-package).
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)
(unless package-archive-contents
  (package-refresh-contents))

;; Give live Elisp Flymake access to `lisp/' and all installed `elpa/' packages.
(setq elisp-flymake-byte-compile-load-path (cons "./" load-path))

(require 'use-package)
(setq use-package-always-ensure t)

;; Core environment and interface
(require 'pet-core)
(require 'pet-editing)
(require 'pet-completion)
(require 'pet-looks)
(require 'pet-terminal)

;; Workflows and languages
(require 'pet-git)
(require 'pet-notes)
(require 'pet-languages)
(require 'pet-lisp)
(require 'pet-odin)

(provide 'init)
;;; init.el ends here
