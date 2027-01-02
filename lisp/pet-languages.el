;;; pet-languages.el --- programming languages, LSP, debugging, and AI -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Tree-sitter defaults, Eglot LSP with safe explicit format-on-save, Flymake,
;; Eldoc, Dape debugging, language modes (Elisp, Go, Clojure, HTML, Fish,
;; SQL, Markdown, JSONC), and gptel AI integration.
;;
;;; Code:

(require 'treesit)
(require 'use-package)

(defvar gptel-backend)
(defvar gptel-model)
(defvar gptel-openai-oauth-login-method)
(defvar sql-mode-map)
(declare-function eglot-code-action-organize-imports "eglot")
(declare-function eglot-format-buffer "eglot")
(declare-function eglot-managed-p "eglot")
(declare-function eglot-server-capable "eglot")
(declare-function gptel-make-openai-oauth "gptel-openai-oauth")
(declare-function no-littering-expand-var-file-name "no-littering")
(declare-function sqlformat-buffer "sqlformat")
(declare-function which-key-add-key-based-replacements "which-key")

;;; Tree-sitter

;; Built-in modes and `clojure-ts-mode' ship their own grammar sources;
;; declare only third-party modes that do not.
(setq treesit-language-source-alist
      '((odin "https://github.com/tree-sitter-grammars/tree-sitter-odin")))

;; Install missing grammars on demand and prefer built-in `*-ts-mode' variants.
(setopt treesit-auto-install-grammar 'always
        treesit-enabled-modes t)

;; Emacs 31 maps `.json', `.toml', `.lua', `.yml'/`.yaml', and `Dockerfile'
;; automatically via `treesit-enabled-modes'.  Register only what needs
;; explicit wiring: `.jsonc' and `markdown-ts-mode' (so `elpa/markdown-mode'
;; pulled in by Forge does not claim Markdown files, and so Eglot can autoload
;; `markdown-ts-view-mode' for hover docs).
(use-package json-ts-mode
  :ensure nil
  :mode "\\.jsonc\\'")

(use-package markdown-ts-mode
  :ensure nil
  :commands (markdown-ts-mode markdown-ts-view-mode)
  :mode ("\\.md\\'" "\\.markdown\\'"))

;;; Language Server Protocol (Eglot) and debugging (Dape)

(defun pet/eglot-format-and-save (&optional arg)
  "Format an Eglot-managed buffer (and organize Go imports), then save it.
ARG is forwarded to `save-buffer'.  Bound to `save-buffer' instead of
`before-save-hook' so `auto-save-visited-mode' never reformats half-typed
code or deletes unused imports on idle pauses."
  (interactive "P")
  (when (eglot-managed-p)
    (when (derived-mode-p 'go-ts-mode)
      (ignore-errors
        (eglot-code-action-organize-imports (point-min) (point-max))))
    (when (eglot-server-capable :documentFormattingProvider)
      ;; A formatter error must never block saving the buffer.
      (condition-case err
          (eglot-format-buffer)
        (error
         (message "Saving %s unformatted: %s"
                  (buffer-name) (error-message-string err))))))
  (save-buffer arg))

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "C-c s" "lsp"))

(use-package eglot
  :ensure nil
  :defer t
  :hook (((go-ts-mode go-mod-ts-mode go-work-ts-mode clojure-ts-mode)
          . eglot-ensure))
  ;; Use `C-c s' for LSP actions so they never collide with `C-c a' (`gptel-add'),
  ;; `C-c l' (`avy-goto-line'), or CIDER's `C-c C-c' / `C-c C-f'.
  :bind (:map eglot-mode-map
              ([remap save-buffer] . pet/eglot-format-and-save)
              ("C-c s f" . eglot-format-buffer)
              ("C-c s r" . eglot-rename)
              ("C-c s a" . eglot-code-actions)
              ("C-c s o" . eglot-code-action-organize-imports))
  :config
  (setq eglot-autoshutdown t
        eglot-autoreconnect t
        eglot-sync-connect nil
        eglot-events-buffer-config '(:size 0 :format short)
        eglot-extend-to-xref t
        eglot-ignored-server-capabilities '(:foldingRangeProvider)
        eglot-documentation-renderer 'markdown-ts-view-mode
        eglot-code-action-indications nil))

;; Load snippet support with Eglot so servers learn about it on first connect.
(use-package eglot-tempel
  :after eglot
  :functions eglot-tempel-mode
  :config
  (eglot-tempel-mode 1))

;; Press `C-x C-a' to load the debugger prefix (`b' breakpoint, `d' debug).
(use-package dape
  :bind-keymap ("C-x C-a" . dape-global-map))

;;; Diagnostics, documentation, and general coding helpers

(use-package flymake
  :ensure nil
  :hook (prog-mode . flymake-mode)
  :bind (:map flymake-mode-map
              ("C-c ! n" . flymake-goto-next-error)
              ("C-c ! p" . flymake-goto-prev-error)
              ("C-c ! l" . flymake-show-buffer-diagnostics)
              ("C-c ! P" . flymake-show-project-diagnostics)))

(use-package eldoc
  :ensure nil
  :defer t
  :custom
  (eldoc-echo-area-prefer-doc-buffer t))

(use-package eldoc-box
  :bind ("C-c d" . eldoc-box-help-at-point))

(use-package hl-todo
  :custom-face
  (hl-todo ((t (:slant italic))))
  :hook ((prog-mode . hl-todo-mode)
         (yaml-ts-mode . hl-todo-mode)))

(use-package rainbow-delimiters
  :hook ((lisp-mode . rainbow-delimiters-mode)
         (sly-mrepl-mode . rainbow-delimiters-mode)
         (emacs-lisp-mode . rainbow-delimiters-mode)
         (clojure-ts-mode . rainbow-delimiters-mode)
         (cider-repl-mode . rainbow-delimiters-mode)))

;;; Emacs Lisp

(use-package elisp-mode
  :ensure nil
  :defer t
  :preface
  (defun pet/elisp-eldoc-setup ()
    "Show live variable values alongside docstrings in Eldoc."
    (remove-hook 'eldoc-documentation-functions #'elisp-eldoc-var-docstring t)
    (add-hook 'eldoc-documentation-functions
              #'elisp-eldoc-var-docstring-with-value nil t))
  :custom
  ;; Enable Emacs 31's semantic analyzer (locals, globals, macros, faces,
  ;; unused bindings).
  (elisp-fontify-semantically t)
  :hook (emacs-lisp-mode . pet/elisp-eldoc-setup)
  ;; Match SLY and CIDER eval/REPL muscle memory.
  :bind (:map emacs-lisp-mode-map
              ("C-c C-c" . eval-defun)
              ("C-c C-k" . eval-buffer)
              ("C-c C-z" . ielm)))

(use-package pp
  :ensure nil
  :bind ([remap eval-expression] . pp-eval-expression))

(use-package macrostep
  :bind ((:map emacs-lisp-mode-map
               ("C-c C-m" . macrostep-expand))
         (:map lisp-interaction-mode-map
               ("C-c C-m" . macrostep-expand))))

(use-package elisp-demos
  :defer t
  :functions elisp-demos-advice-helpful-update
  :init
  (with-eval-after-load 'helpful
    (advice-add 'helpful-update :after #'elisp-demos-advice-helpful-update)))

(use-package eros
  :hook (emacs-lisp-mode . eros-mode))

(use-package elisp-autofmt
  :commands (elisp-autofmt-mode elisp-autofmt-buffer)
  :custom
  (elisp-autofmt-python-bin "python3"))

(use-package ielm
  :ensure nil
  :defer t
  :custom
  (ielm-history-file-name
   (no-littering-expand-var-file-name "ielm-history.eld"))
  :config
  (setq ielm-prompt "λ "))

;;; Clojure

(use-package clojure-ts-mode
  :mode (("\\.clj\\'" . clojure-ts-mode)
         ("\\.edn\\'" . clojure-ts-mode)
         ("\\.bb\\'" . clojure-ts-mode)
         ("\\.cljs\\'" . clojure-ts-clojurescript-mode)
         ("\\.cljc\\'" . clojure-ts-clojurec-mode)
         ("\\.cljd\\'" . clojure-ts-clojuredart-mode))
  :interpreter ("bb" . clojure-ts-mode)
  :custom
  (clojure-ts-toplevel-inside-comment-form t)
  :hook (clojure-ts-mode . subword-mode))

;; CIDER enables `cider-mode' automatically on jack-in or connect via
;; `cider-auto-mode', keeping buffers clean until a REPL is active.
;; Skip compile-time loading (`:no-require') because CIDER's `queue'
;; dependency still loads deprecated `cl' when expanded from source.
(use-package cider
  :defer t
  :no-require t
  :defines cider-repl-mode-map
  :custom
  (cider-eldoc-display-for-symbol-at-point nil)
  (cider-repl-display-help-banner nil)
  (cider-save-file-on-load t)
  (cider-ns-save-files-on-refresh t)
  (nrepl-hide-special-buffers t)
  (cider-repl-display-output-before-window-boundaries t)
  (cider-repl-buffer-size-limit 10000)
  ;; Keep `cider-use-xref' enabled (disabling it makes CIDER bind `M-.'
  ;; directly to `cider-find-var'), and place CIDER's xref backend behind
  ;; Eglot so `clojure-lsp' resolves definitions first with CIDER as fallback.
  (cider-xref-fn-depth 90)
  (cider-font-lock-dynamically nil)
  :bind (:map cider-repl-mode-map
              ("C-c C-l" . cider-repl-clear-buffer)))

;;; HTML

(use-package mhtml-ts-mode
  :ensure nil
  :defer t
  :preface
  (defun pet/html-setup ()
    "Turn off Flymake in HTML buffers, which have no useful checker."
    ;; `mhtml-ts-mode' only offers `tidy', which reads template tags such as
    ;; `{% if %}' as broken HTML.  The 2006 version shipped with macOS also
    ;; rejects HTML5 tags like `<main>', so nearly every line ends up
    ;; underlined.  `web-mode' has no checker at all.
    (flymake-mode -1))
  :hook (mhtml-ts-mode . pet/html-setup))

;; Understands template tags inside HTML.  Plain HTML stays in `mhtml-ts-mode';
;; a project opts in through `auto-mode-alist' in its `.dir-locals.el'.
(use-package web-mode
  :defer t
  :custom
  ;; The `django' engine also covers Tera (Zola) and Jinja.  Set it here
  ;; because `web-mode' picks an engine before directory-local variables apply.
  (web-mode-engines-alist '(("django" . "\\.html\\'")))
  ;; Indent `<script>' and `<style>' contents one level, like other elements.
  (web-mode-script-padding 4)
  (web-mode-style-padding 4)
  :hook (web-mode . pet/html-setup))

;;; Shell and SQL

(use-package fish-mode
  :defer t)

(use-package sqlformat
  :if (executable-find "sqlfluff")
  :commands (sqlformat sqlformat-buffer)
  :preface
  (defun pet/sql-format-and-save (&optional arg)
    "Format the current SQL buffer with sqlfluff, then save it.
ARG is forwarded to `save-buffer'."
    (interactive "P")
    (condition-case err
        (sqlformat-buffer)
      (error
       (message "Saving %s unformatted: %s"
                (buffer-name) (error-message-string err))))
    (save-buffer arg))
  :init
  (with-eval-after-load 'sql
    (keymap-set sql-mode-map "<remap> <save-buffer>" #'pet/sql-format-and-save))
  :custom
  (sqlformat-command 'sqlfluff)
  (sqlformat-args '("--dialect" "postgres")))

;;; AI (gptel)

(use-package gptel
  :commands (gptel gptel-send gptel-menu gptel-rewrite gptel-add)
  :bind (("C-c a" . gptel-add)
         ("C-c i" . gptel-menu))
  :custom
  (gptel-model 'gpt-5.6-sol)
  (gptel-openai-oauth-login-method 'device)
  :custom-face
  (gptel-context-highlight-face ((t (:background unspecified :extend nil))))
  :config
  (setq gptel-backend (gptel-make-openai-oauth "OpenAI-sub")))

(provide 'pet-languages)
;;; pet-languages.el ends here
