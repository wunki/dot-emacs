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

(defvar cendre-themes-palette-overrides)
(defvar fontaine-current-preset)
(defvar ligature-composition-table)
(defvar pet/after-reload-config-hook)
(declare-function face-remap-remove-relative "face-remap")
(declare-function olivetti-mode "olivetti")
(declare-function olivetti-set-window "olivetti")

(defconst pet/default-theme 'cendre
  "Theme loaded at startup when Cendre is available.")

(defconst pet/fallback-theme 'modus-vivendi-tinted
  "Built-in theme used if `pet/default-theme' is unavailable.")

(defconst pet/cendre-directory (expand-file-name "~/Code/cendre-emacs")
  "Local checkout directory for `cendre-themes'.")

(defconst pet/cendre-repository "https://github.com/wunki/cendre-themes.git"
  "Fallback Git repository for `cendre-themes' when no local checkout exists.")

;; Each text font needs its own code size and leading, because fonts differ in
;; x-height and built-in line height at the same point size.  Literata (t) has
;; a tall built-in ascent, so it only needs space below the line, and 0.80x code
;; reaches ~81% of its x-height.  Valkyrie (blog) has a tighter line box, so it
;; needs space on both sides, and Triplicate's small letters need 0.85x.
(defconst pet/prose-tuning
  '((blog :heading-family "Valkyrie A" :code-scale 0.85 :leading (0.10 . 0.22))
    (t :heading-family "Inter" :code-scale 0.80 :leading (0.0 . 0.10)))
  "Prose settings per Fontaine preset; t applies to presets not listed.")

(defun pet/prose-tuning (key)
  "Return the prose setting KEY for the current Fontaine preset."
  (plist-get (alist-get (bound-and-true-p fontaine-current-preset)
                        pet/prose-tuning
                        (alist-get t pet/prose-tuning))
             key))

;;; Fonts (Fontaine)

;; Apply Fontaine once on the first graphical frame. A daemon starts without
;; one, while a direct terminal session should never load Fontaine at all.
(defun pet/setup-fontaine-for-frame (frame)
  "Apply the active or saved Fontaine preset on graphical FRAME."
  (when (display-graphic-p frame)
    (with-selected-frame frame
      (fontaine-set-preset
       (or (bound-and-true-p fontaine-current-preset)
           (fontaine-restore-latest-preset)
           'ibm))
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
                   :default-family "Comic Code Ligatures")
                  (martian
                   :default-family "Martian Mono"
                   :default-weight light
                   :default-width semi-condensed)
                  (argon
                   :default-family "Monaspace Argon"
                   :line-spacing (3 . 3))
                  (intel
                   :default-family "Intel One Mono")
                  ;; The fonts of petar.dev.  Both are licensed, so install
                  ;; the OTF files by hand.  Triplicate has small letters for
                  ;; its size, hence 12pt instead of 11pt, and both families
                  ;; ship only regular and bold.  Its lines sit close
                  ;; together, so add space to match the site's code (1.56x).
                  (blog
                   :default-family "Triplicate A Code"
                   :default-height 120
                   :fixed-pitch-family "Triplicate A Code"
                   :variable-pitch-family "Valkyrie A"
                   :bold-weight bold
                   :line-spacing (2 . 3))
                  (t
                   :default-family "Maple Mono Normal"
                   :default-weight regular
                   :default-height 110
                   ;; Use `IBM Plex Mono' for `fixed-pitch' (clean 1.30x line
                   ;; box, matching the default `ibm' preset) at 1.0x for
                   ;; non-prose buffers; `pet/prose-mode-setup' scales it down
                   ;; by `pet/prose-tuning' inside prose buffers.
                   :fixed-pitch-family "IBM Plex Mono"
                   :fixed-pitch-weight nil
                   :fixed-pitch-height 1.0
                   :fixed-pitch-serif-family nil
                   :variable-pitch-family "Literata"
                   :variable-pitch-weight nil
                   :variable-pitch-height 1.35
                   :bold-family nil
                   :bold-weight medium
                   :italic-family nil
                   :italic-slant italic
                   :line-spacing (1 . 1)))))

(defvar-local pet/prose-face-remaps nil
  "Face-remap cookies installed by `pet/apply-prose-buffer-style'.")

(defun pet/prose-code-box (face)
  "Return the vertical padding `:box' plist for inline code FACE, or nil.
Carves top and bottom margin in the page background color so stacked pills
never touch across lines, scaled from a live graphical frame's character
height so proportions hold across font scaling and daemon TTY reloads."
  (when-let* ((frame (or (and (display-graphic-p) (selected-frame))
                         (seq-find #'display-graphic-p (frame-list))))
              (bg (face-background 'default frame t))
              ((and (stringp bg) (not (string-prefix-p "unspecified" bg))))
              ((facep face))
              (fbg (face-background face frame t))
              ((and (stringp fbg) (not (string-prefix-p "unspecified" fbg)))))
    (let ((char-h (frame-char-height frame)))
      `(:line-width (,(max 1 (round (* char-h 0.06)))
                     . ,(- (max 2 (round (* char-h 0.16)))))
        :color ,bg))))

(defun pet/apply-prose-buffer-style ()
  "Apply buffer-local prose leading, cursor, and face remaps idempotently."
  ;; Relative leading (~1.60x total) scales cleanly with font size.
  ;; Use a steady 2px bar cursor so proportional glyphs and blank lines never
  ;; make a box cursor jump between wide blocks and thin bars.
  (setq-local line-spacing (pet/prose-tuning :leading)
              cursor-type '(bar . 2))
  ;; Clear prior remaps so reloading config never stacks relative scaling.
  (mapc #'face-remap-remove-relative pet/prose-face-remaps)
  ;; `variable-pitch-mode' remaps `default' to `variable-pitch' (1.35x), so
  ;; relative `:height' values in prose buffers multiply from 1.35x.  Scale
  ;; `fixed-pitch' down so inline code and fenced blocks sit quietly inside
  ;; prose, and use the true Bold cut since most presets set `bold' to `medium'.
  ;; Keep `markdown-ts-code-span' `:box' buffer-local so `markdown-ts-view-mode'
  ;; (used by Eglot/eldoc-box on a dimmed popup surface) stays untouched.
  (setq pet/prose-face-remaps
        (delq nil
              (list (face-remap-add-relative 'fixed-pitch :height (pet/prose-tuning :code-scale))
                    (face-remap-add-relative 'bold :weight 'bold)
                    (when (derived-mode-p 'markdown-ts-mode)
                      (when-let* ((box (pet/prose-code-box 'markdown-ts-code-span)))
                        (face-remap-add-relative 'markdown-ts-code-span :box box)))))))

(defun pet/prose-mode-setup ()
  "Enable editorial reading typography in prose buffers."
  (variable-pitch-mode 1)
  (visual-line-mode 1)
  ;; Org relies on `visual-wrap-prefix-mode' for hanging list/quote wraps;
  ;; Markdown manages its own `line-prefix'/`wrap-prefix' hanging gutter.
  (unless (derived-mode-p 'markdown-ts-mode)
    (visual-wrap-prefix-mode 1))
  (unless (bound-and-true-p olivetti-mode)
    (olivetti-mode 1))
  (pet/apply-prose-buffer-style))

(defun pet/refresh-prose-buffers (&rest _)
  "Reapply prose typography and face tweaks to open prose buffers."
  (pet/apply-prose-face-tweaks)
  (dolist (buf (buffer-list))
    (unless (string-prefix-p " " (buffer-name buf))
      (with-current-buffer buf
        (when (and (derived-mode-p 'org-mode 'markdown-ts-mode)
                   (not (derived-mode-p 'markdown-ts-view-mode)))
          (pet/apply-prose-buffer-style))))))

;; Use book-serif typography and a centered column only in prose modes, leaving
;; code, YAML, TOML, and Git commit buffers monospace.
(add-hook 'org-mode-hook #'pet/prose-mode-setup)
(add-hook 'markdown-ts-mode-hook #'pet/prose-mode-setup)
(add-hook 'pet/after-reload-config-hook #'pet/refresh-prose-buffers)

;;; Themes

(defun pet/disable-enabled-themes (&rest _)
  "Disable active themes before a new theme is loaded."
  (mapc #'disable-theme custom-enabled-themes))

(defface pet/markdown-gutter
  '((t :inherit (fixed-pitch font-lock-comment-face)
       :slant normal :weight regular :height 0.85))
  "Face for hanging Markdown gutter markers and spacer prefixes."
  :group 'faces)

(defface pet/markdown-frontmatter-key
  '((t :inherit (fixed-pitch font-lock-comment-face) :slant normal))
  "Face for Markdown frontmatter delimiters and keys."
  :group 'faces)

(defface pet/markdown-frontmatter-value
  '((t :inherit (fixed-pitch shadow)))
  "Face for Markdown frontmatter values."
  :group 'faces)

(defun pet/apply-prose-face-tweaks ()
  "Refine Org and Markdown prose faces after a theme or mode loads."
  ;; Inherit `italic' only (not `variable-pitch'): `variable-pitch-mode'
  ;; already remaps `default' to 1.35x Literata, so inheriting `variable-pitch'
  ;; again would square its height to 1.82x.
  (dolist (face '(org-quote org-verse markdown-ts-block-quote))
    (when (facep face)
      (set-face-attribute face nil
                          :inherit 'italic
                          :foreground 'unspecified
                          :background 'unspecified)))
  ;; Dim visible Markdown syntax delimiters and link URLs like iA Writer so
  ;; punctuation recedes cleanly behind styled prose.
  (dolist (face '(markdown-ts-delimiter markdown-ts-link-destination))
    (when (facep face)
      (set-face-attribute face nil
                          :inherit 'font-lock-comment-face
                          :foreground 'unspecified
                          :slant 'normal)))
  (when (facep 'org-document-title)
    (set-face-attribute 'org-document-title nil
                        :family (pet/prose-tuning :heading-family)))
  (dolist (face '(modus-themes-heading-0
                  modus-themes-heading-1
                  modus-themes-heading-2
                  modus-themes-heading-3
                  modus-themes-heading-4
                  modus-themes-heading-5
                  modus-themes-heading-6))
    (when (facep face)
      (set-face-attribute face nil :family (pet/prose-tuning :heading-family))))
  (dolist (face '(org-meta-line org-document-info-keyword))
    (when (facep face)
      (set-face-attribute face nil :height 0.85)))
  ;; Keep metadata values (`#+date:', `#+author:', etc.) in the same compact
  ;; monospace scale as their keys instead of giant body serif.
  (when (facep 'org-document-info)
    (set-face-attribute 'org-document-info nil
                        :inherit 'fixed-pitch
                        :height 0.85))
  (when (facep 'org-modern-tag)
    (let ((fg (face-foreground 'org-document-info nil t))
          (tag-bg (face-background 'org-code nil t)))
      (when (and (stringp fg) (not (string-prefix-p "unspecified" fg)))
        (set-face-attribute 'org-modern-tag nil :foreground fg))
      (when (and (stringp tag-bg) (not (string-prefix-p "unspecified" tag-bg)))
        (set-face-attribute 'org-modern-tag nil :background tag-bg))))
  (when (or (display-graphic-p)
            (seq-some #'display-graphic-p (frame-list)))
    (dolist (face '(org-code org-verbatim))
      (when (facep face)
        (set-face-attribute face nil :box (pet/prose-code-box face))))))

(defun pet/refresh-prose-scale (&rest _)
  "Re-sync prose inline-code boxes and Olivetti widths after font scaling."
  (when (or (display-graphic-p)
            (seq-some #'display-graphic-p (frame-list)))
    (pet/refresh-prose-buffers)
    (when (fboundp 'olivetti-set-window)
      (dolist (win (window-list nil 'no-minibuf))
        (when (buffer-local-value 'olivetti-mode (window-buffer win))
          (olivetti-set-window win))))))

(advice-add 'load-theme :before #'pet/disable-enabled-themes)
(advice-add 'global-text-scale-adjust :after #'pet/refresh-prose-scale)
(add-hook 'enable-theme-functions #'pet/refresh-prose-buffers)
;; Also re-syncs prose face boxes on a daemon's first graphical frame, since
;; `pet/setup-fontaine-for-frame' applies the Fontaine preset there.
(add-hook 'fontaine-set-preset-hook #'pet/refresh-prose-scale)
(with-eval-after-load 'org-faces
  (pet/apply-prose-face-tweaks))
(with-eval-after-load 'org-modern
  (pet/apply-prose-face-tweaks))
(with-eval-after-load 'markdown-ts-mode
  (pet/apply-prose-face-tweaks))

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
  ;; Restrained heading scale relative to `variable-pitch' Literata (since
  ;; `variable-pitch-mode' multiplies float heights by 1.35x).  Leaves Magit,
  ;; Dired, and minibuffer section headers at default monospace via `t'.
  (modus-themes-headings
   '((0 . (bold 1.7))
     (1 . (bold 1.45))
     (2 . (medium 1.22))
     (3 . (medium 1.08))
     (4 . (medium 1.0))
     (5 . (medium 1.0))
     (6 . (medium 1.0))
     (agenda-structure . (medium 1.3))
     (agenda-date . (medium 1.12))
     (t . t)))
  (modus-themes-common-palette-overrides
   '((bg-region bg-lavender)
     (fg-region unspecified))))

;; Editorial prose palette overrides for Cendre: bright parchment titles/H1s,
;; warm wood-fire subheadings, terracotta links, and recessed code surfaces.
(setq cendre-themes-palette-overrides
      '((fg-heading-0 cendre-fg)
        (fg-heading-1 cendre-fg)
        (fg-heading-2 cendre-ember)
        (fg-heading-3 cendre-brass)
        (bg-prose-block-contents cendre-bg1)
        (bg-prose-block-delimiter cendre-bg1)
        (fg-prose-block-delimiter cendre-comment)
        (bg-prose-code cendre-bg1)
        (bg-prose-verbatim cendre-bg1)
        ;; Parens are dimmed (`paren-face'), so give the matching pair at point
        ;; a background that is easy to find.
        (bg-paren-match cendre-bg3)
        (fg-link cendre-cinder)
        (underline-link cendre-cinder)))

;; Lisp `:keywords' share the builtin face.  In bold they outshine the function
;; names around them, so keep their color but drop the weight.
(custom-set-faces
 '(font-lock-builtin-face ((t (:weight normal)))))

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

;; Activate Fontaine after `load-theme' so its `:bold-weight medium' overrides
;; the theme's `bold' face instead of being clobbered on startup or reload.
(if-let* ((frame (seq-find #'display-graphic-p (frame-list))))
    (pet/setup-fontaine-for-frame frame)
  (when (daemonp)
    (add-hook 'after-make-frame-functions #'pet/setup-fontaine-for-frame)))

;;; Ligatures, icons, and modeline

(use-package ligature
  :if (or (daemonp) (display-graphic-p))
  :functions (ligature-set-ligatures global-ligature-mode)
  :config
  ;; Reset prior ligature tables before applying so reloads never chain parent
  ;; composition tables or leave removed ligatures active in open buffers.
  (when (bound-and-true-p global-ligature-mode)
    (global-ligature-mode -1))
  (setq ligature-composition-table nil)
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
