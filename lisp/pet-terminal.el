;;; pet-terminal.el --- terminal emulator, daemon sessions, and TRAMP -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Terminal client capabilities (tmux clipboard, KKP, mouse), Eat terminal
;; emulator, terminal daemon layout persistence, and SSH TRAMP configuration.
;;
;;; Code:

(require 'use-package)

(defvar project-prefix-map)

;;; Terminal client capabilities and Eat

;; Send kills through tmux to its paste buffer and the local clipboard via OSC 52.
(use-package term/tmux
  :ensure nil
  :defer t
  :config
  (add-to-list 'xterm-tmux-extra-capabilities 'setSelection))

(use-package eat
  :preface
  (defun pet/eat-display-tweaks ()
    "Prevent recentering in Eat so full-screen TUIs redraw cleanly."
    (setq-local scroll-conservatively 10000))
  (defun pet/eat-with-connection-locals (orig &rest args)
    "Apply connection-local variables around ORIG called with ARGS.
Ensures remote `eat' and `eat-project' pick up the TRAMP SSH shell profile
even when invoked from Dired, Magit, or a local buffer."
    (with-connection-local-variables
      (apply orig args)))
  :init
  (with-eval-after-load 'project
    (keymap-set project-prefix-map "t" #'eat-project))
  :bind ("C-c t" . eat)
  :custom
  (eat-kill-buffer-on-exit t)
  :hook (eat-mode . pet/eat-display-tweaks)
  :config
  ;; Prefer Fish locally without assuming a Homebrew path.  The SSH TRAMP
  ;; profile below overrides this so remote Eat starts the remote login shell.
  (when-let* ((fish (executable-find "fish")))
    (setq explicit-shell-file-name fish))
  (advice-add 'eat--1 :around #'pet/eat-with-connection-locals))

;; KKP distinguishes modified keys that terminals otherwise report identically.
(use-package kkp
  :if (or (daemonp) (not (display-graphic-p)))
  :config
  (global-kkp-mode 1))

;; Mouse support for terminal frames, including SSH clients.
(use-package xt-mouse
  :ensure nil
  :if (or (daemonp) (not (display-graphic-p)))
  :config
  (xterm-mouse-mode 1))

;;; Persistent terminal layout across daemon reconnects

;; Keep the last closed terminal frame's window layout in memory while the
;; daemon stays alive, ignoring child frames (such as Corfu popups) and
;; refusing to overwrite an already-split terminal frame on `emacsclient FILE'.
(defvar pet/terminal-window-state nil
  "Window state from the most recently closed top-level terminal frame.")

(defun pet/save-terminal-window-state (frame)
  "Remember the window layout of top-level terminal FRAME before deletion."
  (when (and (daemonp)
             (frame-live-p frame)
             (not (display-graphic-p frame))
             (not (frame-parent frame))
             (not (frame-initial-p frame)))
    (condition-case err
        (setq pet/terminal-window-state
              (window-state-get (frame-root-window frame)))
      (error
       (message "Could not save terminal window layout: %s"
                (error-message-string err))))))

(defun pet/restore-terminal-window-state ()
  "Restore the last terminal window layout onto a fresh terminal frame."
  (when (and pet/terminal-window-state
             (not (display-graphic-p))
             (one-window-p t))
    (condition-case err
        (window-state-put pet/terminal-window-state
                          (frame-root-window)
                          'safe)
      (error
       (message "Could not restore terminal window layout: %s"
                (error-message-string err))))))

(when (daemonp)
  (add-hook 'delete-frame-functions #'pet/save-terminal-window-state)
  (add-hook 'server-after-make-frame-hook #'pet/restore-terminal-window-state))

;;; Remote editing over SSH (TRAMP)

;; Connection reuse and keepalives live in ~/.ssh/config (ControlMaster auto,
;; ControlPersist, ServerAliveInterval).  Defer to that and avoid per-idle
;; remote writes so Eglot, project.el, compile, and Magit stay responsive on
;; /ssh:host: paths.
(defun pet/tramp-skip-vc-refresh (&rest _)
  "Skip `vc-refresh-state' on remote TRAMP buffers."
  (and buffer-file-name (file-remote-p buffer-file-name)))

(defun pet/backup-enable-p (name)
  "Enable backups only for local files matching `normal-backup-enable-predicate'.
NAME is the file path being saved."
  (and (not (file-remote-p name))
       (normal-backup-enable-predicate name)))

(use-package tramp
  :ensure nil
  :defer t
  :defines (tramp-use-connection-share)
  :config
  (setq tramp-default-method "ssh"
        tramp-use-connection-share nil
        tramp-verbose 1
        tramp-completion-use-auth-sources nil
        remote-file-name-inhibit-cache 60
        remote-file-name-inhibit-locks t
        remote-file-name-inhibit-auto-save t
        remote-file-name-inhibit-auto-save-visited t)

  ;; Inherit the remote login shell's PATH so Eglot and compile find tools in
  ;; ~/.local/bin and mise shims.
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)

  ;; Run async remote processes directly over the ControlMaster socket, and
  ;; override any local macOS Fish path so remote Eat starts the remote login
  ;; shell (Eat runs `sh -c <program>').
  (connection-local-set-profile-variables
   'pet/tramp-ssh-profile
   '((tramp-direct-async-process . t)
     (explicit-shell-file-name . "exec ${SHELL:-/bin/sh} -l")))
  (connection-local-set-profiles
   '(:application tramp :protocol "ssh")
   'pet/tramp-ssh-profile)

  ;; Skip synchronous per-file VC probes on remote buffers without touching
  ;; `vc-ignore-dir-regexp', so `project.el', Eglot, and Magit keep working,
  ;; and keep remote files from being copied into local plaintext backups.
  (setq backup-enable-predicate #'pet/backup-enable-p)
  (advice-add 'vc-refresh-state :before-until #'pet/tramp-skip-vc-refresh))

(provide 'pet-terminal)
;;; pet-terminal.el ends here
