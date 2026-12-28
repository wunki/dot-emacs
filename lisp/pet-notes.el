;;; pet-notes.el --- note taking with Org mode and Denote -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Personal knowledge and journal notes use Denote under `pet/notes-directory'.
;; Project development logs remain regular NOTES.org files in their projects.
;;
;;; Code:

(require 'use-package)

(defvar project-prefix-map)
(declare-function org-end-of-subtree "org")
(declare-function project-current "project")
(declare-function project-root "project")
(declare-function which-key-add-key-based-replacements "which-key")

(defvar pet/notes-directory "~/Notes"
  "Directory holding personal Denote notes.")

(defvar-keymap pet/notes-map
  :doc "Keymap for creating, connecting, and retrieving notes.")

(keymap-global-set "C-c n" pet/notes-map)

(with-eval-after-load 'which-key
  (which-key-add-key-based-replacements "C-c n" "notes"))

;;; Project NOTES.org helpers

(defun pet/project-notes-file ()
  "Return the NOTES.org path for the current project."
  (if-let* ((project (project-current)))
      (expand-file-name "NOTES.org" (project-root project))
    (user-error "Not in a project")))

(defun pet/ensure-project-note ()
  "Open and initialize the current project's NOTES.org file."
  (let ((notes-file (pet/project-notes-file)))
    (find-file notes-file)
    (when (= (point-min) (point-max))
      (let ((title (file-name-nondirectory
                    (directory-file-name
                     (file-name-directory notes-file)))))
        (insert "* " title "\n\n")))
    (goto-char (point-min))))

(defun pet/find-project-note ()
  "Find and open the current project note."
  (interactive)
  (pet/ensure-project-note))

(defun pet/insert-project-note ()
  "Insert a note under today's heading in the current project note."
  (interactive)
  (let* ((today-header (format-time-string "<%Y-%m-%d %a>"))
         (today-heading-regexp
          (concat "^\\*\\* " (regexp-quote today-header) "\\s-*$")))
    (pet/ensure-project-note)
    (cond
     ((re-search-forward today-heading-regexp nil t)
      (org-end-of-subtree t t)
      (unless (bolp) (insert "\n"))
      (unless (looking-back "\n\n" (max (point-min) (- (point) 2)))
        (insert "\n")))
     ((re-search-forward "^\\*\\s-+" nil t)
      (forward-line 1)
      (insert "\n** " today-header "\n\n")
      (forward-line -1))
     (t
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert "\n** " today-header "\n\n")
      (forward-line -1)))))

(with-eval-after-load 'project
  (keymap-set project-prefix-map "n" #'pet/find-project-note)
  (keymap-set project-prefix-map "N" #'pet/insert-project-note))

;;; Org, Denote, and distraction-free writing

(use-package org
  :ensure nil
  :defer t
  :hook (org-mode . visual-line-mode)
  :custom
  (org-startup-indented t)
  (org-pretty-entities t))

(use-package denote
  :custom
  (denote-directory pet/notes-directory)
  ;; Build keyword completion from the notes we actually create.
  (denote-known-keywords nil)
  :bind (:map pet/notes-map
              ("n" . denote)
              ("f" . denote-open-or-create)
              ("l" . denote-link-or-create)
              ("b" . denote-backlinks)
              ("d" . denote-sort-dired)
              ("r" . denote-rename-file)
              ("x" . denote-region))
  :hook ((after-init . denote-rename-buffer-mode)
         (dired-mode . denote-dired-mode-in-directories)))

(use-package denote-journal
  :bind (:map pet/notes-map
              ("j" . denote-journal-new-or-existing-entry))
  :custom
  (denote-journal-title-format 'day-date-month-year))

(use-package consult-denote
  :functions consult-denote-mode
  :bind (:map pet/notes-map
              ("g" . consult-denote-grep))
  :custom
  (consult-denote-grep-command #'consult-ripgrep)
  :init
  (with-eval-after-load 'denote
    (consult-denote-mode 1)))

(use-package olivetti
  :custom
  (olivetti-body-width 0.6)
  :bind ("<f9>" . olivetti-mode))

(provide 'pet-notes)
;;; pet-notes.el ends here
