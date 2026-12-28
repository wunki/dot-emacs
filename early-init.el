;;; early-init.el --- early startup configuration -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Runs before package initialization and before the initial GUI frame is
;; created.  Keep GC startup tuning, eln-cache redirection, and frame chrome
;; here to avoid startup flicker and resizes.
;;
;;; Code:

;; Defer garbage collection during startup, then restore a practical runtime
;; budget once Emacs finishes initializing.
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 16 1024 1024)
                  gc-cons-percentage 0.2)))

;; Redirect native-compilation cache to match `no-littering'.
(when (fboundp 'startup-redirect-eln-cache)
  (startup-redirect-eln-cache
   (convert-standard-filename
    (expand-file-name "var/eln-cache/" user-emacs-directory))))

;; Package initialization happens explicitly in `init.el'.
(setq package-enable-at-startup nil)

;; Configure GUI frame chrome before the first frame is drawn.
(setq frame-inhibit-implied-resize t
      frame-resize-pixelwise t
      frame-title-format nil)

(dolist (mode '(menu-bar-mode tool-bar-mode scroll-bar-mode))
  (when (fboundp mode)
    (funcall mode -1)))

(dolist (parameter '((vertical-scroll-bars . nil)
                     (internal-border-width . 10)
                     (right-fringe . 8)
                     (tool-bar-lines . 0)))
  (setf (alist-get (car parameter) default-frame-alist)
        (cdr parameter)))

(when (eq system-type 'darwin)
  (defvar ns-use-proxy-icon)
  (defvar ns-pop-up-frames)
  (setq ns-use-proxy-icon nil
        ns-pop-up-frames nil)
  (setf (alist-get 'ns-transparent-titlebar default-frame-alist) t))

(provide 'early-init)
;;; early-init.el ends here
