;;; pet-git.el --- Git and version control -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Built-in VC defaults, Magit, Forge, diff-hl indicators, and Git helpers.
;;
;;; Code:

(require 'use-package)

(use-package vc
  :ensure nil
  :defer t
  :init
  ;; Only Git is used; skipping other VC backends removes probe overhead on
  ;; every file open, locally and over TRAMP.
  (setq vc-handled-backends '(Git)
        vc-follow-symlinks t)
  :custom
  (vc-dir-auto-hide-up-to-date 'revert)
  (vc-allow-rewriting-published-history t))

(use-package magit
  :preface
  (defun pet/git-commit-fill-column ()
    "Wrap Git commit bodies at 72 columns."
    (setq-local fill-column 72))
  :custom
  (git-commit-summary-max-length 72)
  :bind ("C-c g" . magit-status)
  :hook (git-commit-mode . pet/git-commit-fill-column))

;; GitHub and GitLab integration (Magit binds `'' and `N' to `forge-dispatch').
(use-package forge
  :after magit)

(use-package gitignore-templates
  :commands (gitignore-templates-insert
             gitignore-templates-new-file))

(use-package git-link
  :defer t)

;; Show uncommitted hunks in the fringe (or margin in terminals), staying off
;; remote TRAMP files to avoid SSH polling.
(use-package diff-hl
  :demand t
  :preface
  (defun pet/diff-hl-update-margin (&optional frame)
    "Use margin indicators on terminal FRAME and fringes on graphical frames."
    (unless (frame-parent frame)
      (diff-hl-margin-mode (if (display-graphic-p frame) -1 1))))
  :custom
  (diff-hl-disable-on-remote t)
  (diff-hl-flydiff-delay 0.5)
  :hook ((dired-mode . diff-hl-dired-mode-unless-remote)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :config
  (global-diff-hl-mode 1)
  (diff-hl-flydiff-mode 1)
  (if (daemonp)
      (add-hook 'after-make-frame-functions #'pet/diff-hl-update-margin)
    (pet/diff-hl-update-margin (selected-frame))))

(provide 'pet-git)
;;; pet-git.el ends here
