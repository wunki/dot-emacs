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
(unless (bound-and-true-p package--initialized)
  (package-initialize)
  (unless package-archive-contents
    (package-refresh-contents)))

;; Give live Elisp Flymake access to `lisp/' and all installed `elpa/' packages.
(setq elisp-flymake-byte-compile-load-path (cons "./" load-path))

(require 'use-package)
(setq use-package-always-ensure t)

(defconst pet/config-modules
  '(;; Core environment and interface
    pet-core
    pet-editing
    pet-completion
    pet-looks
    pet-terminal
    ;; Workflows and languages
    pet-git
    pet-notes
    pet-languages
    pet-lisp
    pet-odin)
  "Ordered list of configuration modules loaded from `lisp/'.")

(unless (bound-and-true-p pet/reloading-config)
  (mapc #'require pet/config-modules))

(provide 'init)
;;; init.el ends here
