;;; pet-lisp.el --- Common Lisp and SLY configuration -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Source-first Common Lisp workflow using SLY, ASDF project detection,
;; `sly-asdf' system commands, and in-Emacs HyperSpec lookup.
;;
;;; Code:

(require 'cl-lib)
(require 'use-package)

(defvar sly-contribs)
(declare-function no-littering-expand-var-file-name "no-littering")
(declare-function sly "sly")
(declare-function sly-connected-p "sly")
(declare-function sly-mrepl "sly-mrepl")

;; SLY adds its bundled contrib directory only when a connection starts, so
;; expose it early for `sly-indentation' and `sly-mrepl'.
(eval-and-compile
  (when-let* ((library (locate-library "sly")))
    (add-to-list 'load-path
                 (expand-file-name "contrib" (file-name-directory library)))))

;;; ASDF project detection (works even without Git)

(defun pet/project-find-asdf-system (dir)
  "Find a local Common Lisp ASDF project root for DIR."
  (unless (file-remote-p dir)
    (when-let* ((root (locate-dominating-file
                       dir
                       (lambda (directory)
                         (ignore-errors
                           (directory-files directory nil "\\.asd\\'"))))))
      (cons 'asdf-system root))))

(cl-defmethod project-root ((project (head asdf-system)))
  "Return the root directory of ASDF system PROJECT."
  (cdr project))

;; Run after `project-try-vc' so Git repos use VC's cached lookup and `.gitignore'.
(add-hook 'project-find-functions #'pet/project-find-asdf-system 90)

;;; Common Lisp mode and HyperSpec

(use-package lisp-mode
  :ensure nil
  :defer t
  :preface
  (defun pet/common-lisp-setup ()
    "Configure Common Lisp indentation and disable empty Flymake in `lisp-mode'."
    (setq-local lisp-indent-function #'common-lisp-indent-function)
    ;; Common Lisp has no Flymake backend; SLY reports live SBCL compiler
    ;; notes via `M-n'/`M-p' without a misleading empty Flymake counter.
    (flymake-mode -1))
  :hook (lisp-mode . pet/common-lisp-setup)
  :config
  (put 'defsystem 'common-lisp-indent-function 1))

;; Open HyperSpec pages inside Emacs with EWW.
(use-package browse-url
  :ensure nil
  :defer t
  :config
  (add-to-list
   'browse-url-handlers
   '("https://www\\.lispworks\\.com/reference/HyperSpec/" . eww-browse-url)))

;;; SLY and ASDF integration

(defvar pet/sly-source-buffer nil
  "Source buffer to return to when toggling out of the SLY MREPL.")

(defun pet/sly-mrepl-dwim ()
  "Start SLY, switch to the MREPL, or toggle back to the last source buffer."
  (interactive)
  (cond
   ((derived-mode-p 'sly-mrepl-mode)
    (if (buffer-live-p pet/sly-source-buffer)
        (pop-to-buffer pet/sly-source-buffer)
      (sly-mrepl 'pop-to-buffer)))
   ((not (sly-connected-p))
    (when (bound-and-true-p sly-mode)
      (setq pet/sly-source-buffer (current-buffer)))
    (call-interactively #'sly))
   (t
    (when (bound-and-true-p sly-mode)
      (setq pet/sly-source-buffer (current-buffer)))
    (sly-mrepl 'pop-to-buffer))))

(use-package sly
  :init
  ;; `sly-fancy' already includes `sly-mrepl', `sly-indentation',
  ;; `sly-trace-dialog', and `sly-stickers'.
  (setq sly-contribs '(sly-fancy sly-profiler sly-asdf sly-macrostep))
  :custom
  (inferior-lisp-program "sbcl")
  (sly-kill-without-query-p t)
  ;; Remap `sly-mrepl' in `sly-mode-map' so `C-c C-z' survives `sly-mrepl'
  ;; loading and toggles back from the REPL; also bind `C-c C-z' in
  ;; `sly-editing-mode-map' so it works before the first connection.
  :bind ((:map sly-mode-map
               ([remap sly-mrepl] . pet/sly-mrepl-dwim)
               ("C-c C-r" . sly-compile-region)
               ("C-c C-a l" . sly-asdf-load-system)
               ("C-c C-a t" . sly-asdf-test-system)
               ("C-c C-a r" . sly-asdf-reload-system)
               ("C-c C-d d" . sly-describe-symbol)
               ("C-c C-d h" . sly-hyperspec-lookup))
         (:map sly-editing-mode-map
               ("C-c C-z" . pet/sly-mrepl-dwim))))

(use-package sly-indentation
  :ensure nil
  :after sly
  :demand t)

(use-package sly-mrepl
  :ensure nil
  :after sly
  :custom
  (sly-mrepl-history-file-name
   (no-littering-expand-var-file-name "sly/mrepl-history"))
  (sly-mrepl-prevent-duplicate-history 'move)
  ;; Use the buffer-local variant so `electric-pair-mode' never leaks
  ;; globally into `paredit-mode' buffers.
  :hook (sly-mrepl-mode . electric-pair-local-mode))

(use-package sly-asdf
  :after sly
  :commands (sly-asdf-load-system
             sly-asdf-test-system
             sly-asdf-reload-system))

;; Inline incremental macro expansion (`C-c M-e') in Common Lisp buffers.
(use-package sly-macrostep
  :after sly
  :defer t)

(provide 'pet-lisp)
;;; pet-lisp.el ends here
