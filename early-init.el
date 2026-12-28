;;; early-init.el --- early startup configuration -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Runs before package initialization and before the initial GUI frame is
;; created.  Keep GC startup tuning, eln-cache redirection, and frame chrome
;; here to avoid startup flicker and resizes.
;;
;;; Code:

(defvar native-comp-async-report-warnings-errors)

;; Defer garbage collection and file-name handler regex matching during startup,
;; then restore practical runtime values once Emacs finishes initializing.
(defvar pet/startup-file-name-handler-alist file-name-handler-alist
  "Saved `file-name-handler-alist' restored after startup.")

(setq gc-cons-threshold most-positive-fixnum
      file-name-handler-alist nil
      read-process-output-max (* 1024 1024)
      native-comp-async-report-warnings-errors 'silent)

;; Restore `file-name-handler-alist' on `after-init-hook' (depth -100) before
;; `command-line-1' opens CLI files (such as `.gpg', `.gz', or `/ssh:' paths).
(add-hook 'after-init-hook
          (lambda ()
            (setq file-name-handler-alist
                  (delete-dups
                   (append file-name-handler-alist
                           pet/startup-file-name-handler-alist))))
          -100)

;; Keep Emacs 31's `gc-cons-percentage' default (1.0) so runtime GC waits until
;; the heap doubles, avoiding frequent pauses during editing.
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 32 1024 1024))))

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
