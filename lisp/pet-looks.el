;;; pet-looks.el --- fonts, themes, icons, and modeline -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Visual presentation: Fontaine typography presets, Cendre theme with a
;; built-in Modus fallback, ligatures, Nerd Font icons, and doom-modeline.
;; Frame chrome lives in `early-init.el' so it applies before the first frame.
;;
;;; Code:

(require 'package)
(require 'package-vc)
(require 'use-package)

(defvar pet/default-theme 'cendre
  "Theme loaded at startup when Cendre is available.")

(defvar pet/fallback-theme 'modus-vivendi-tinted
  "Built-in theme used if `pet/default-theme' is unavailable.")

(defvar pet/cendre-directory (expand-file-name "~/Code/cendre-emacs")
  "Local checkout directory for `cendre-themes'.")

(defvar pet/cendre-repository "https://github.com/wunki/cendre-themes.git"
  "Fallback Git repository for `cendre-themes' when no local checkout exists.")

(defvar pet/org-typography-font-family "iA Writer Quattro S"
  "Font family for Org document titles and headings.")

;;; Fonts (Fontaine)

;; Apply Fontaine once on the first graphical frame. A daemon starts without
;; one, while a direct terminal session should never load Fontaine at all.
(defun pet/setup-fontaine-for-frame (frame)
  "Apply the saved Fontaine preset once when graphical FRAME appears."
  (when (display-graphic-p frame)
    (with-selected-frame frame
      (fontaine-set-preset (or (fontaine-restore-latest-preset) 'ibm))
      (fontaine-mode 1))
    (remove-hook 'after-make-frame-functions #'pet/setup-fontaine-for-frame)))

(use-package fontaine
  :commands (fontaine-mode fontaine-restore-latest-preset fontaine-set-preset)
  :init
  (setq-default text-scale-remap-header-line t)
  (setq-default fontaine-presets
                '((regular)
                  (ibm
                   :default-family "IBM Plex Mono")
                  (jetbrains
                   :default-family "JetBrains Mono")
                  (go
                   :default-family "GoMono Nerd Font"
                   :line-spacing (3 . 3))
                  (source-code-pro
                   :default-family "Source Code Pro"
                   :line-spacing (3 . 3))
                  (space
                   :default-family "Space Mono")
                  (comic
                   :default-family "Comic Code")
                  (martian
                   :default-family "Martian Mono"
                   :default-weight light
                   :default-width semi-condensed)
                  (argon
                   :default-family "Monaspace Argon"
                   :line-spacing (3 . 3))
                  (intel
                   :default-family "Intel One Mono")
                  (t
                   :default-family "Maple Mono Normal"
                   :default-weight regular
                   :default-height 110
                   :fixed-pitch-family nil
                   :fixed-pitch-weight nil
                   :fixed-pitch-height 1.0
                   :fixed-pitch-serif-family nil
                   :variable-pitch-family "iA Writer Duo S"
                   :variable-pitch-weight nil
                   :variable-pitch-height 1.0
                   :bold-family nil
                   :bold-weight medium
                   :italic-family nil
                   :italic-slant italic
                   :line-spacing (1 . 1))))
  (if (daemonp)
      (add-hook 'after-make-frame-functions #'pet/setup-fontaine-for-frame)
    (pet/setup-fontaine-for-frame (selected-frame))))

;; Use proportional typography only in prose modes, leaving YAML, TOML,
;; markup, and Git commit buffers monospace.
(add-hook 'org-mode-hook #'variable-pitch-mode)
(add-hook 'markdown-ts-mode-hook #'variable-pitch-mode)

;;; Themes

(defun pet/disable-enabled-themes (&rest _)
  "Disable active themes before a new theme is loaded."
  (mapc #'disable-theme custom-enabled-themes))

(defun pet/apply-org-typography (theme &rest _)
  "Apply shared Org title and heading typography after THEME is enabled."
  (when (memq theme '(cendre cendre-medium cendre-soft))
    (custom-theme-set-faces
     theme
     `(org-document-title
       ((t (:family ,pet/org-typography-font-family
            :height 1.35 :weight regular))) t)
     `(outline-1
       ((t (:family ,pet/org-typography-font-family
            :height 1.25 :weight medium))) t)
     `(outline-2
       ((t (:family ,pet/org-typography-font-family
            :height 1.15 :weight regular))) t)
     `(outline-3
       ((t (:family ,pet/org-typography-font-family
            :height 1.08 :weight regular))) t))))

(advice-add 'load-theme :before #'pet/disable-enabled-themes)
(add-hook 'enable-theme-functions #'pet/apply-org-typography)

;; Keep ELPA `modus-themes' installed because `cendre-themes' builds on it,
;; and configure it as the built-in fallback theme family.
(use-package modus-themes
  :defer t
  :custom
  (modus-themes-to-toggle '(modus-vivendi-tinted modus-operandi-tinted))
  (modus-themes-bold-constructs t)
  (modus-themes-italic-constructs t)
  (modus-themes-variable-pitch-ui nil)
  (modus-themes-mixed-fonts t)
  (modus-themes-common-palette-overrides
   '((bg-region bg-lavender)
     (fg-region unspecified))))

(defun pet/load-cendre-themes ()
  "Load `cendre-themes' from `pet/cendre-directory' if present, else GitHub.
Return non-nil when `cendre-themes' is available."
  (if (file-directory-p pet/cendre-directory)
      (progn
        ;; Prepend the local checkout so it shadows any installed copy in `elpa/'.
        (setq load-path
              (cons pet/cendre-directory
                    (delete pet/cendre-directory load-path)))
        (let ((theme-dir (file-name-as-directory pet/cendre-directory)))
          (setq custom-theme-load-path
                (cons theme-dir (delete theme-dir custom-theme-load-path))))
        (require 'cendre-themes nil t))
    (unless (package-installed-p 'cendre-themes)
      (condition-case err
          (package-vc-install pet/cendre-repository nil 'Git 'cendre-themes)
        (error
         (message "Could not install `cendre-themes' from %s: %s"
                  pet/cendre-repository (error-message-string err)))))
    (require 'cendre-themes nil t)))

(if (pet/load-cendre-themes)
    (load-theme pet/default-theme :no-confirm)
  (load-theme pet/fallback-theme :no-confirm))

;;; Ligatures, icons, and modeline

(use-package ligature
  :if (or (daemonp) (display-graphic-p))
  :functions (ligature-set-ligatures global-ligature-mode)
  :config
  (ligature-set-ligatures
   'prog-mode
   '(".." ".=" "..." "..<" "::" ":::" ":=" "::=" ";;" ";;;" "??" "???"
     ".?" "?." ":?" "?:" "?=" "**" "***" "/*" "*/" "/**"
     "<-" "->" "-<" ">-" "<--" "-->" "<<-" "->>" "-<<" ">>-" "<-<" ">->"
     "<-|" "|->" "-|" "|-" "||-" "<!--" "<#--" "<=" "=>" ">=" "<==" "==>"
     "<<=" "=>>" "=<<" ">>=" "<=<" ">=>" "<=|" "|=>" "<=>" "<==>" "||="
     "|=" "//=" "/="
     "<<" ">>" "<<<" ">>>" "<>" "<$" "$>" "<$>" "<+" "+>" "<+>" "<:" ":<"
     "<:<" ">:" ":>" "<~" "~>" "<~>" "<<~" "<~~" "~~>" "~~" "<|" "|>"
     "<|>" "<||" "||>" "<|||" "|||>" "</" "/>" "</>" "<*" "*>" "<*>" ":?>"
     "#(" "#{" "#[" "]#" "#!" "#?" "#=" "#_" "#_(" "##" "###" "####"
     "[|" "|]" "[<" ">]" "{!!" "!!}" "{|" "|}" "{{" "}}" "{{--" "--}}"
     "{!--" "//" "///" "!!"
     "www" "@_" "&&" "&&&" "&=" "~@" "++" "+++" "/\\" "\\/" "_|_" "||"
     "=:" "=:=" "=!=" "==" "===" "=/=" "=~" "~-" "^=" "__" "!=" "!==" "-~"
     "--" "---"))
  (global-ligature-mode 1))

(use-package nerd-icons
  :defer t)

(use-package nerd-icons-dired
  :hook (dired-mode . nerd-icons-dired-mode))

(use-package doom-modeline
  :functions doom-modeline-mode
  :init (doom-modeline-mode 1)
  :custom
  (doom-modeline-icon t)
  (doom-modeline-major-mode-icon nil)
  (doom-modeline-check-icon nil)
  (doom-modeline-env-version nil)
  (doom-modeline-project-detection 'project)
  (doom-modeline-buffer-encoding 'nondefault))

(use-package hide-mode-line
  :bind ("C-c m" . global-hide-mode-line-mode))

(provide 'pet-looks)
;;; pet-looks.el ends here
