;;; pet-core.el --- core defaults, environment, and global bindings -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Core Emacs defaults, filesystem hygiene, process environment, Dired,
;; help buffers, compilation output, and global keybindings.
;;
;;; Code:

(require 'use-package)

(defvar ns-command-modifier)
(defvar ns-option-modifier)
(defvar pet/config-modules)
(declare-function ansi-color-compilation-filter "ansi-color")
(declare-function mise-default-exclude "mise")
(declare-function ns-do-hide-emacs "ns-win")

;;; Filesystem hygiene

(use-package no-littering
  :demand t
  :functions no-littering-theme-backups
  :config
  (no-littering-theme-backups))

;;; Startup, encoding, and defaults

(set-language-environment "UTF-8")

(defun display-startup-echo-area-message ()
  "Replace the default startup echo-area message with a custom one."
  (message "Home is where your REPL is."))

(setq inhibit-startup-screen t
      initial-scratch-message ";;;  -*- lexical-binding: t; -*-\n"
      use-file-dialog nil
      use-dialog-box nil
      cursor-in-non-selected-windows nil
      ring-bell-function #'ignore
      confirm-nonexistent-file-or-buffer nil
      use-short-answers t
      create-lockfiles nil
      delete-by-moving-to-trash t
      view-lossage-auto-refresh t)

;; Backups (stored under `var/backup/' by `no-littering').
(setq backup-by-copying t
      version-control t
      delete-old-versions t
      kept-new-versions 20
      kept-old-versions 5)

;; Auto-revert files and Dired buffers when changed on disk.
(use-package autorevert
  :ensure nil
  :custom
  (auto-revert-verbose nil)
  (global-auto-revert-non-file-buffers t)
  :config
  (global-auto-revert-mode 1))

;; Built-in Emacs 31 ergonomics and UI/redisplay performance.
(repeat-mode 1)
(winner-mode 1)
(editorconfig-mode 1)
(pixel-scroll-precision-mode 1)
(global-so-long-mode 1)

;; Assume LTR paragraphs and disable paired-bracket bidi scanning, keep
;; fontification off the input path, skip tall-line vscroll scans, and retain
;; glyph caches across GC.
(setq-default bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t
      fast-but-imprecise-scrolling t
      redisplay-skip-fontification-on-input t
      auto-window-vscroll nil
      inhibit-compacting-font-caches t)

;; Keep temporary buffers compact without collapsing normal windows.
(temp-buffer-resize-mode 1)
(setq temp-buffer-max-height 8)

;;; Process environment

;; GUI applications and systemd daemons inherit a minimal PATH, so import the
;; login shell environment before packages resolve external programs.
(use-package exec-path-from-shell
  :if (or (daemonp) (display-graphic-p))
  :functions exec-path-from-shell-initialize
  :custom
  (exec-path-from-shell-variables '("PATH" "MANPATH" "SSH_AUTH_SOCK"))
  :config
  (unless (bound-and-true-p pet/reloading-config)
    (exec-path-from-shell-initialize)))

;; Prepend mise shims for GUI/daemon sessions and track per-project env via mise.
(let* ((shims-dir (expand-file-name "~/.local/share/mise/shims"))
       (path (getenv "PATH"))
       (path-entries (and path (split-string path path-separator t))))
  (when (and (file-directory-p shims-dir)
             (not (member shims-dir path-entries)))
    (setenv "PATH" (concat shims-dir path-separator path))
    (add-to-list 'exec-path shims-dir)))

;; Activate `mise-mode' only inside directories with a project-level mise
;; config; global tools already resolve through `~/.local/share/mise/shims',
;; avoiding 5-6 synchronous `mise' subprocesses on every unrelated buffer open.
(defconst pet/mise-global-config-dirs
  (mapcar (lambda (dir) (directory-file-name (expand-file-name dir)))
          (list "~"
                (or (getenv "XDG_CONFIG_HOME") "~/.config")
                "/etc"))
  "Ancestor directories ignored when checking for project-level mise configs.")

(defun pet/mise-project-config-p (dir)
  "Return non-nil if DIR holds a project-level mise configuration file."
  (let ((canon (directory-file-name (expand-file-name dir))))
    (and (not (member canon pet/mise-global-config-dirs))
         (seq-some (lambda (name)
                     (file-exists-p (expand-file-name name dir)))
                   '("mise.toml" ".mise.toml"
                     "mise.local.toml" ".mise.local.toml"
                     ".tool-versions"
                     "mise/config.toml" ".mise/config.toml")))))

(defun pet/mise-exclude-p ()
  "Exclude buffers outside projects that define a local mise configuration."
  (or (mise-default-exclude)
      (not default-directory)
      (not (locate-dominating-file default-directory
                                   #'pet/mise-project-config-p))))

(use-package mise
  :if (executable-find "mise")
  :custom
  (mise-exclude-predicate #'pet/mise-exclude-p)
  :hook (after-init . global-mise-mode))

;;; Built-in tools

(use-package which-key
  :ensure nil
  :custom
  (which-key-idle-delay 0.5)
  (which-key-sort-order 'which-key-description-order)
  ;; Leave `<prefix> C-h' to Embark instead of competing with which-key paging.
  (which-key-use-C-h-commands nil)
  :config
  (which-key-mode 1))

(use-package xref
  :ensure nil
  :defer t
  :config
  (when (executable-find "rg")
    (setq xref-search-program 'ripgrep)))

(use-package project
  :ensure nil
  :defer t
  :custom (project-vc-extra-root-markers '(".project")))

(use-package compile
  :ensure nil
  :defer t
  :preface
  (defun pet/compilation-color-output ()
    "Render ANSI colors in compilation buffers without breaking `grep-mode'."
    (unless (derived-mode-p 'grep-mode)
      (ansi-color-compilation-filter)))
  :hook (compilation-filter . pet/compilation-color-output))

(use-package dired
  :ensure nil
  :defer t
  :hook (dired-mode . dired-hide-details-mode)
  :custom
  ;; Recompute after importing PATH; Emacs caches its default earlier.
  (insert-directory-program (or (executable-find "gls") "ls"))
  ;; macOS BSD `/bin/ls' rejects `--dired'; probe normally for GNU `ls' or Linux.
  (dired-use-ls-dired
   (if (and (eq system-type 'darwin)
            (equal (executable-find insert-directory-program) "/bin/ls"))
       nil
     'unspecified))
  (dired-dwim-target t)
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'top)
  (dired-kill-when-opening-new-dired-buffer t)
  (dired-hide-details-hide-absolute-location t))

(use-package dired-x
  :ensure nil
  :hook (dired-mode . dired-omit-mode)
  :custom
  (dired-omit-verbose nil)
  (dired-omit-files "\\`[.]?#\\|\\`[.][.]?\\'\\|\\`\\.DS_Store\\'"))

(use-package ibuffer
  :ensure nil
  :defer t
  :custom
  (ibuffer-human-readable-size t))

;; Visualize whitespace on demand without silently rewriting buffers on save.
(use-package whitespace
  :ensure nil
  :commands whitespace-mode
  :custom
  (whitespace-style
   '(face spaces empty tabs newline trailing
     space-mark tab-mark newline-mark))
  (whitespace-display-mappings
   '((space-mark 32 [183] [46])
     (newline-mark ?\n [172 ?\n] [36 ?\n])
     (newline-mark ?\r [182] [35])
     (tab-mark ?\t [187 ?\t] [62 ?\t]))))

(use-package goto-addr
  :ensure nil
  :bind (:map goto-address-highlight-keymap
              ("C-c C-o" . goto-address-at-point))
  :hook (magit-process-mode . goto-address-mode)
  :custom
  (goto-address-mail-face 'link)
  (goto-address-mail-mouse-face 'highlight))

(use-package helpful
  :custom
  (helpful-max-buffers 1)
  :bind (("C-h f" . helpful-callable)
         ("C-h F" . helpful-function)
         ("C-h v" . helpful-variable)
         ("C-h k" . helpful-key)
         ("C-h x" . helpful-command)
         ("C-h ." . helpful-at-point)))

;;; Global commands and keybindings

(defun pet/keyboard-quit-dwim ()
  "Quit intelligently: cancel region, close completions, or abort minibuffer."
  (interactive)
  (cond
   ((region-active-p)
    (keyboard-quit))
   ((derived-mode-p 'completion-list-mode)
    (delete-completion-window))
   ((> (minibuffer-depth) 0)
    (abort-recursive-edit))
   (t
    (keyboard-quit))))

(defvar pet/reloading-config nil
  "Non-nil while `pet/reload-config' is reloading configuration modules.")

(defvar pet/after-reload-config-hook nil
  "Hook run by `pet/reload-config' after reloading modules to refresh buffers.")

(defun pet/edit-emacs-configuration ()
  "Find and open a file in the Emacs configuration."
  (interactive)
  (let ((default-directory user-emacs-directory))
    (call-interactively #'project-find-file)))

(defun pet/reload-config ()
  "Reload `init.el' and all configuration modules, then refresh open buffers.
Saves any unsaved `.el' buffers under `user-emacs-directory' first, reloads
every module in `pet/config-modules' via `load' (bypassing `require'), runs
`pet/after-reload-config-hook', and flushes font-lock in open buffers."
  (interactive)
  (save-some-buffers
   t
   (lambda ()
     (and buffer-file-name
          (string-suffix-p ".el" buffer-file-name)
          (file-in-directory-p buffer-file-name user-emacs-directory))))
  (let ((pet/reloading-config t)
        (init-file (expand-file-name "init.el" user-emacs-directory)))
    (condition-case-unless-debug err
        (load init-file nil 'nomessage)
      (error
       (error "Failed reloading init.el: %s" (error-message-string err))))
    (dolist (module pet/config-modules)
      (let ((file (expand-file-name (format "lisp/%s.el" module)
                                    user-emacs-directory)))
        (condition-case-unless-debug err
            (load file nil 'nomessage)
          (error
           (error "Failed reloading %s: %s"
                  (file-relative-name file user-emacs-directory)
                  (error-message-string err)))))))
  (run-hooks 'pet/after-reload-config-hook)
  (dolist (buf (buffer-list))
    (unless (string-prefix-p " " (buffer-name buf))
      (with-current-buffer buf
        (when (bound-and-true-p font-lock-mode)
          (font-lock-flush)))))
  (message "Reloaded %d configuration modules." (length pet/config-modules)))

(keymap-global-set "C-g" #'pet/keyboard-quit-dwim)
(keymap-global-set "C-x C-m" #'execute-extended-command)
(keymap-global-set "C-c I" #'pet/edit-emacs-configuration)
(keymap-global-set "C-c R" #'pet/reload-config)
(keymap-global-set "C-c r" #'rename-visited-file)

;; Scale text across all buffers by default.
(keymap-global-set "C-x C-=" #'global-text-scale-adjust)
(keymap-global-set "C-x C-+" #'global-text-scale-adjust)
(keymap-global-set "C-x C-0" #'global-text-scale-adjust)
(keymap-global-set "C-x C--" #'global-text-scale-adjust)

;; Letter aliases for window-layout flipping alongside Emacs 31's `C-x w' arrows.
(keymap-global-set "C-x w f h" #'window-layout-flip-leftright)
(keymap-global-set "C-x w f v" #'window-layout-flip-topdown)

;; On macOS, map Command to Meta and Option to Super.  Keep `M-h' as
;; `mark-paragraph' in terminal frames while letting GUI frames hide Emacs.
(defun pet/mac-hide-or-mark-paragraph ()
  "Hide Emacs in macOS graphical frames, or mark paragraph in terminals."
  (interactive)
  (call-interactively (if (display-graphic-p)
                          #'ns-do-hide-emacs
                        #'mark-paragraph)))

(when (eq system-type 'darwin)
  (setq ns-command-modifier 'meta
        ns-option-modifier 'super)
  (keymap-global-set "M-h" #'pet/mac-hide-or-mark-paragraph)
  (keymap-global-set "s-h" #'mark-paragraph))

(provide 'pet-core)
;;; pet-core.el ends here
