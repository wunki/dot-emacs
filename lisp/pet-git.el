;;; pet-git.el --- Git and version control -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Built-in VC defaults, Magit, Forge, diff-hl fringe indicators, and Git
;; helpers.
;;
;;; Code:

(require 'use-package)

(declare-function diff-hl-flydiff-mode "diff-hl-flydiff")
(declare-function modus-themes-get-color-value "modus-themes")
(declare-function modus-themes-known-p "modus-themes")

;; Bypass Apple's `/usr/bin/git' xcrun shim (~2x slower per git process call).
(defconst pet/local-git-executable
  (or (and (eq system-type 'darwin)
           (seq-find #'file-executable-p
                     '("/opt/homebrew/bin/git"
                       "/usr/local/bin/git"
                       "/Library/Developer/CommandLineTools/usr/bin/git"
                       "/Applications/Xcode.app/Contents/Developer/usr/bin/git")))
      "git")
  "Local Git executable path, bypassing macOS's `/usr/bin/git' xcrun shim.")

(use-package vc
  :ensure nil
  :defer t
  :init
  ;; Only Git is used; skipping other VC backends removes probe overhead on
  ;; every file open, locally and over TRAMP.
  (setq vc-handled-backends '(Git)
        vc-follow-symlinks t)
  :custom
  (vc-git-program pet/local-git-executable)
  (vc-dir-auto-hide-up-to-date 'revert)
  (vc-allow-rewriting-published-history t))

(use-package magit
  :preface
  (defun pet/git-commit-fill-column ()
    "Wrap Git commit bodies at 72 columns."
    (setq-local fill-column 72))
  :custom
  (magit-git-executable pet/local-git-executable)
  (git-commit-summary-max-length 72)
  :bind ("C-c g" . magit-status)
  :hook (git-commit-mode . pet/git-commit-fill-column))

;; GitHub and GitLab integration.  Forge's autoloads bind `'' and `N' in
;; `magit-mode-map', so defer loading Forge and SQLite until actually invoked.
(use-package forge
  :defer t)

(use-package git-link
  :defer t)

;; Show uncommitted hunks as a clean 2-pixel colored bar in the fringe (falling
;; back automatically to the margin on terminal frames), staying off TRAMP.
(defun pet/diff-hl-fringe-bar (&rest _)
  "Return the thin fringe bitmap used for all `diff-hl' hunk lines."
  'pet/diff-hl-bar)

(defun pet/diff-hl-theme-colors (theme &rest _)
  "Style `diff-hl' bars with THEME's diff foreground colors and no box fill.
Modus-family themes (including Cendre) set only a `:background' on `diff-hl-*'
faces, which paints a solid fringe block behind a bright outline bitmap."
  (when (and (string-prefix-p "modus-" (symbol-name theme))
             (not (fboundp 'modus-themes-known-p)))
    (require 'modus-themes nil t))
  (when (and (fboundp 'modus-themes-known-p)
             (modus-themes-known-p theme))
    (let ((color (lambda (name) (modus-themes-get-color-value name t theme))))
      (custom-theme-set-faces
       theme
       `(diff-hl-insert
         ((t (:inherit nil :foreground ,(funcall color 'fg-added) :background unspecified))) t)
       `(diff-hl-change
         ((t (:inherit nil :foreground ,(funcall color 'fg-changed) :background unspecified))) t)
       `(diff-hl-delete
         ((t (:inherit nil :foreground ,(funcall color 'fg-removed) :background unspecified))) t)))))

(use-package diff-hl
  :demand t
  :functions global-diff-hl-mode
  :custom
  (diff-hl-disable-on-remote t)
  (diff-hl-draw-borders nil)
  (diff-hl-flydiff-delay 0.5)
  (diff-hl-fringe-bmp-function #'pet/diff-hl-fringe-bar)
  :hook ((dired-mode . diff-hl-dired-mode-unless-remote)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :config
  (when (fboundp 'define-fringe-bitmap)
    (define-fringe-bitmap 'pet/diff-hl-bar [#b00110000] 1 8 '(top t)))
  (add-hook 'enable-theme-functions #'pet/diff-hl-theme-colors)
  (mapc #'pet/diff-hl-theme-colors custom-enabled-themes)
  (global-diff-hl-mode 1)
  (diff-hl-flydiff-mode 1))

(provide 'pet-git)
;;; pet-git.el ends here
