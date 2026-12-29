;;; pet-completion.el --- minibuffer, in-buffer completion, and snippets -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Minibuffer completion (Vertico, Marginalia, Orderless, Consult, Embark),
;; in-buffer completion (Corfu, Cape), snippets (Tempel), and completion
;; history.
;;
;;; Code:

(require 'use-package)

(defvar no-littering-etc-directory)
(defvar no-littering-var-directory)
(declare-function consult-xref "consult-xref")
(declare-function corfu-history-mode "corfu-history")
(declare-function corfu-popupinfo-mode "corfu-popupinfo")
(declare-function nerd-icons-corfu-formatter "nerd-icons-corfu")
(declare-function tempel-expand "tempel")

;;; Minibuffer completion and search

;; Hide commands that do not apply to the current major mode in `M-x', and
;; prevent the cursor from stepping backward into the minibuffer prompt text.
(setq read-extended-command-predicate #'command-completion-default-include-p
      minibuffer-prompt-properties
      '(read-only t cursor-intangible t face minibuffer-prompt))
(add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

(use-package vertico
  :functions vertico-mode
  :custom
  (vertico-cycle t)
  :init
  (vertico-mode 1))

(use-package vertico-directory
  :ensure nil
  :after vertico
  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

(use-package marginalia
  :functions marginalia-mode
  :init
  (marginalia-mode 1))

;; Activate after `marginalia-mode' so completion candidates get Nerd Icons
;; immediately instead of waiting for a later hook run.
(use-package nerd-icons-completion
  :after marginalia
  :functions nerd-icons-completion-mode
  :config
  (nerd-icons-completion-mode 1))

(use-package orderless
  :defer t
  :custom
  (completion-styles '(orderless basic))
  ;; Clear Emacs defaults so Orderless applies to buffers, project files,
  ;; xref locations, and symbol help.  Keep `basic partial-completion' on
  ;; `file' for TRAMP hostnames and partial paths, and override Eglot's
  ;; Emacs 31 `eglot-capf' category.
  (completion-category-defaults nil)
  (completion-category-overrides
   '((file (styles basic partial-completion))
     (eglot-capf (styles orderless basic))))
  (completion-pcm-leading-wildcard t))

(use-package consult
  :custom
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  :bind (([remap switch-to-buffer] . consult-buffer)
         ([remap project-switch-to-buffer] . consult-project-buffer)
         ([remap yank-pop] . consult-yank-pop)
         ([remap goto-line] . consult-goto-line)
         ([remap imenu] . consult-imenu)
         ("M-g f" . consult-flymake)
         ("M-s M-g" . consult-ripgrep)
         ("M-s M-f" . consult-fd)
         ("M-s M-o" . consult-outline)
         ("M-s M-l" . consult-line)
         ("M-s M-b" . consult-buffer)))

(use-package embark
  :functions embark-prefix-help-command
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  :bind (("C-." . embark-act)
         ("C-h B" . embark-bindings)))

(use-package embark-consult
  :after (embark consult))

(use-package savehist
  :ensure nil
  :init
  (savehist-mode 1))

(use-package recentf
  :ensure nil
  :defer 1
  :functions recentf-expand-file-name
  :custom
  (recentf-max-menu-items 100)
  (recentf-max-saved-items 100)
  :config
  (add-to-list 'recentf-exclude
               (recentf-expand-file-name no-littering-var-directory))
  (add-to-list 'recentf-exclude
               (recentf-expand-file-name no-littering-etc-directory))
  ;; Suppress routine cleanup noise during startup.
  (let ((inhibit-message t))
    (recentf-mode 1)))

;;; In-buffer completion and snippets

(use-package corfu
  :demand t
  :functions global-corfu-mode
  :custom
  (corfu-cycle t)
  ;; Avoid rapid LSP completionItem/resolve churn, especially over TRAMP.
  (corfu-popupinfo-delay '(0.5 . 0.2))
  :bind (:map corfu-map
              ("SPC" . corfu-insert-separator))
  :config
  (setq tab-always-indent 'complete
        tab-first-completion 'word)
  (global-corfu-mode 1)
  (corfu-popupinfo-mode 1)
  (corfu-history-mode 1))

(use-package nerd-icons-corfu
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

;; Append extra CAPF fallbacks in explicit priority order: file paths first,
;; then dabbrev words.
(use-package cape
  :defer t
  :functions (cape-file cape-dabbrev)
  :init
  (add-hook 'completion-at-point-functions #'cape-file 10)
  (add-hook 'completion-at-point-functions #'cape-dabbrev 20))

(use-package tempel
  :bind (("M-+" . tempel-complete)
         ("M-*" . tempel-insert))
  :preface
  (defun pet/tempel-setup-capf ()
    "Add Tempel snippet expansion to buffer-local completion sources."
    (setq-local completion-at-point-functions
                (cons #'tempel-expand completion-at-point-functions)))
  :hook ((prog-mode . pet/tempel-setup-capf)
         (text-mode . pet/tempel-setup-capf)
         (conf-mode . pet/tempel-setup-capf)))

(use-package tempel-collection
  :defer t)

(provide 'pet-completion)
;;; pet-completion.el ends here
