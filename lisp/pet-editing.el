;;; pet-editing.el --- text editing, movement, and window management -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Everyday buffer editing, auto-save, cursor persistence, structural editing
;; for Lisp, jumping, window switching, and popup buffer management.
;;
;;; Code:

(require 'use-package)

(declare-function popper-echo-mode "popper-echo")

;;; Core editing defaults

(setq-default fill-column 80
              indent-tabs-mode nil
              tab-width 4)

(delete-selection-mode 1)

(setq kill-region-dwim 'emacs-word
      save-interprogram-paste-before-kill t
      kill-do-not-save-duplicates t
      set-mark-command-repeat-pop t
      delete-pair-push-mark t
      isearch-lazy-count t
      isearch-repeat-on-direction-change t
      show-paren-context-when-offscreen 'overlay
      show-paren-not-in-comments-or-strings 'on-mismatch
      undo-limit 1000000
      undo-strong-limit 2000000)

;;; Smart line beginning

(defun pet/move-beginning-of-line (arg)
  "Move to indentation, or to the start of the line if already there.
When ARG is not 1, move forward ARG - 1 lines first, matching
`move-beginning-of-line'."
  (interactive "^p")
  (setq arg (or arg 1))
  (if (/= arg 1)
      (move-beginning-of-line arg)
    (let ((orig (point)))
      (back-to-indentation)
      (when (= orig (point))
        (move-beginning-of-line 1)))))

(keymap-global-set "<remap> <move-beginning-of-line>" #'pet/move-beginning-of-line)

;;; Persistence and auto-save

(use-package saveplace
  :ensure nil
  :init
  (save-place-mode 1))

;; Auto-save local non-encrypted files after 3 seconds of idle time.
;; Set the interval before enabling the mode so Emacs builds a 3s timer
;; (avoiding 1s mid-thought disk, VC, and LSP `didSave' churn).
(defun pet/auto-save-visited-p ()
  "Return non-nil when the current buffer is safe to auto-save on idle."
  (and buffer-file-name
       (not (string-suffix-p ".gpg" buffer-file-name))))

(setq auto-save-visited-interval 3
      auto-save-visited-predicate #'pet/auto-save-visited-p)
(auto-save-visited-mode 1)

;;; Editing packages

(defvar-keymap pet/expreg-repeat-map
  :doc "Repeat map for `expreg' so `C-c e' can be followed by bare `e', `E', or `-'."
  :repeat t
  "e" #'expreg-expand
  "E" #'expreg-contract
  "-" #'expreg-contract)

(use-package expreg
  :bind (("C-c e" . expreg-expand)
         ("C-c E" . expreg-contract))
  :config
  (setq expreg-restore-point-on-quit t))

(use-package goto-chg
  :bind (("C-;" . goto-last-change)
         ("C-:" . goto-last-change-reverse)))

(use-package vundo
  :bind ("C-x u" . vundo)
  :custom
  (vundo-glyph-alist vundo-unicode-symbols))

(defun pet/jinx-available-p ()
  "Return non-nil when `jinx' can load or compile its native Enchant module."
  (and module-file-suffix
       (or (locate-library
            (file-name-with-extension "jinx-mod" module-file-suffix) t)
           (and (executable-find "pkg-config")
                (zerop (call-process "pkg-config" nil nil nil
                                     "--exists" "enchant-2"))))))

;; Fast async spell-checking via Enchant.  Guarded so machines without
;; `enchant-2' (Homebrew `enchant' or Linux `libenchant-2-dev') still start
;; cleanly without a native-module compilation error.
(use-package jinx
  :if (pet/jinx-available-p)
  :hook (after-init . global-jinx-mode)
  :bind (([remap ispell-word] . jinx-correct)
         ("C-M-$" . jinx-languages)))

;; Structural editing for Lisp.  Unbind `M-s' and `M-?' so global Consult
;; search commands and `xref-find-references' work inside Lisp buffers.
(use-package paredit
  :hook ((emacs-lisp-mode . paredit-mode)
         (lisp-data-mode . paredit-mode)
         (lisp-mode . paredit-mode)
         (clojure-ts-mode . paredit-mode)
         (cider-repl-mode . paredit-mode))
  :bind (:map paredit-mode-map
              ("M-s" . nil)
              ("M-?" . nil)))

;;; Jumping, windows, and popups

(use-package avy
  :custom
  (avy-keys '(?a ?o ?e ?u ?i ?d ?h ?t ?n ?s))
  :bind (("C-c c" . avy-goto-char-2)
         ("C-c l" . avy-goto-line)))

(use-package ace-window
  :custom
  (aw-keys '(?a ?o ?e ?u ?h ?t ?n ?l))
  :bind (("M-o" . ace-window)
         ("C-x o" . ace-window)))

;; Side-window Speedbar (built into Emacs 31).
(use-package speedbar
  :ensure nil
  :bind ("M-I" . speedbar-window)
  :custom
  (speedbar-window-default-width 25)
  (speedbar-window-max-width 40))

(use-package popper
  :demand t
  :functions popper-mode
  :bind (("C-`" . popper-toggle)
         ("M-`" . popper-cycle)
         ("C-M-`" . popper-toggle-type))
  :custom
  (popper-group-function #'popper-group-by-project)
  (popper-reference-buffers
   '("\\*Messages\\*"
     "Output\\*$"
     "\\*Async Shell Command\\*"
     "^\\*sly-"
     "^\\*cider-"
     help-mode
     helpful-mode
     compilation-mode))
  :config
  ;; `popper-group-by-project' checks `(fboundp 'project-root)', which is
  ;; defined when `project' loads rather than autoloaded.
  (require 'project)
  (popper-mode 1)
  (popper-echo-mode 1))

(provide 'pet-editing)
;;; pet-editing.el ends here
