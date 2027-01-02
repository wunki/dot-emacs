;;; pet-notes.el --- note taking with Org mode, Markdown, and Denote -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Personal knowledge and journal notes use Denote under `pet/notes-directory'.
;; Project development logs remain regular NOTES.org files in their projects.
;; Markdown files share the same editorial writing setup via `markdown-ts-mode'.
;;
;;; Code:

(require 'treesit)
(require 'use-package)

(defvar markdown-ts-hide-markup)
(defvar org-hide-emphasis-markers)
(defvar org-modern-mode)
(defvar olivetti-body-width)
(defvar pet/after-reload-config-hook)
(defvar project-prefix-map)
(declare-function markdown-ts--apply-ellipsis "markdown-ts-mode")
(declare-function markdown-ts--set-hide-markup "markdown-ts-mode")
(declare-function olivetti-set-window "olivetti")
(declare-function org-end-of-subtree "org")
(declare-function org-modern-mode "org-modern")
(declare-function org-restart-font-lock "org")
(declare-function project-current "project")
(declare-function project-root "project")
(declare-function visual-wrap-prefix-mode "visual-wrap")
(declare-function which-key-add-key-based-replacements "which-key")

(defconst pet/notes-directory "~/Notes"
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
  :custom
  ;; Skip Org's default legacy link modules (ol-gnus, ol-eww, ol-docview, etc.)
  ;; so opening the first Org buffer does not pull in Gnus and friends.
  (org-modules nil)
  ;; Align headings, prose, and code blocks on one clean editorial left margin.
  (org-startup-indented nil)
  (org-hide-emphasis-markers t)
  (org-pretty-entities t)
  (org-ellipsis " ▾")
  ;; Prevent tags from drifting into misaligned columns under proportional fonts.
  (org-auto-align-tags nil)
  (org-tags-column 0)
  (org-special-ctrl-a/e t)
  (org-insert-heading-respect-content t)
  ;; Never split a heading or list item in half on `M-RET', refuse silent edits
  ;; inside folded subtrees, and expose deep headings to `consult-imenu'.
  (org-M-RET-may-split-line '((default . nil)))
  (org-fold-catch-invisible-edits 'show-and-error)
  (org-imenu-depth 7)
  (org-fontify-whole-heading-line t)
  (org-fontify-quote-and-verse-blocks t)
  (org-src-fontify-natively t)
  (org-src-tab-acts-natively t))

(defconst pet/prose-code-padding '(space :relative-width 0.55)
  "Horizontal inner padding replacing hidden inline-code markers in prose.")

(defun pet/org-pad-inline-code (limit)
  "Replace hidden `=' and `~' emphasis markers with padded pills up to LIMIT."
  (when org-hide-emphasis-markers
    (let ((pos (point)))
      (while (< pos limit)
        (unless (get-text-property pos 'org-emphasis)
          (setq pos (next-single-property-change pos 'org-emphasis nil limit)))
        (when (< pos limit)
          (let* ((end (next-single-property-change pos 'org-emphasis nil limit))
                 (close-pos (1- end))
                 (open-char (char-after pos))
                 (inner-face (and (> (- end pos) 2)
                                  (get-text-property (1+ pos) 'face))))
            (when (and inner-face
                       (memq open-char '(?= ?~))
                       (eq (char-after close-pos) open-char)
                       (eq (get-text-property pos 'invisible) t)
                       (eq (get-text-property close-pos 'invisible) t)
                       (memq (if (eq open-char ?=) 'org-verbatim 'org-code)
                             (ensure-list inner-face)))
              (let ((props `(invisible nil display ,pet/prose-code-padding
                             face ,inner-face)))
                (add-text-properties pos (1+ pos) props)
                (add-text-properties close-pos end props)))
            (setq pos end))))))
  nil)

(defun pet/org-pad-src-blocks (limit)
  "Balance top and bottom padding of Org source blocks up to LIMIT."
  (let ((case-fold-search t))
    (while (re-search-forward
            "^[ \t]*#\\+\\(?:begin\\|end\\)_src\\b.*\\(\n\\)?" limit t)
      (let* ((beg (match-beginning 0))
             (end (match-end 0))
             (nl-beg (match-beginning 1))
             (nl-end (match-end 1))
             (faces (ensure-list (get-text-property beg 'face))))
        (cond
         ((and (memq 'org-block-begin-line faces) nl-beg)
          ;; Add breathing room above the language label matching left padding.
          (put-text-property nl-beg nl-end 'line-height '(nil . 1.26)))
         ((memq 'org-block-end-line faces)
          ;; Shrink the hidden closing line into a compact bottom pad matching top.
          (unless (member '(:height 0.55) faces)
            (add-face-text-property beg end '(:height 0.55)))
          (when nl-beg
            (put-text-property nl-beg nl-end
                               'line-height '((nil . 1.0) (nil . 1.0)))))))))
  nil)

(defun pet/org-clean-heading-dates (limit)
  "Render timestamps inside Org headings in the heading face up to LIMIT."
  (while (re-search-forward
          "\\([<[]\\)\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[^]>\n]*\\)\\([]>]\\)"
          limit t)
    (let ((b1 (match-beginning 1)) (e1 (match-end 1))
          (b2 (match-beginning 2)) (e2 (match-end 2))
          (b3 (match-beginning 3)) (e3 (match-end 3)))
      (when-let* ((open (char-after b1))
                  (close (char-after b3))
                  ((or (and (eq open ?<) (eq close ?>))
                       (and (eq open ?\[) (eq close ?\]))))
                  (heading-face
                   (save-excursion
                     (save-match-data
                       (beginning-of-line)
                       (and (looking-at "^\\*+\\( \\)")
                            (get-text-property (match-beginning 1) 'face))))))
        (put-text-property b1 e1 'invisible 'org-modern)
        (put-text-property b3 e3 'invisible 'org-modern)
        (put-text-property b2 e2 'face heading-face))))
  nil)

(defun pet/org-clean-frontmatter (limit)
  "Polish Org frontmatter titles and Denote metadata lines up to LIMIT."
  (let ((case-fold-search t))
    (while (re-search-forward
            "^[ \t]*#\\+\\([a-z]+\\):\\([ \t]*\\)\\([^\n]*\\)\\(\n\\)?" limit t)
      (let* ((beg (match-beginning 0))
             (key (downcase (match-string 1)))
             (key-beg (match-beginning 1))
             (sp-beg (match-beginning 2))
             (sp-end (match-end 2))
             (val-beg (match-beginning 3))
             (val-end (match-end 3))
             (nl-beg (match-beginning 4))
             (nl-end (match-end 4))
             (faces (ensure-list (get-text-property key-beg 'face))))
        (cond
         ;; Skip literal `#+...' lines inside `#+begin_src org' blocks.
         ((get-text-property beg 'src-block))
         ;; Hide `#+title:' and its padding spaces when a title is present so
         ;; the document title sits flush left on the editorial margin.
         ((and (string= key "title")
               (memq 'org-document-info-keyword faces)
               (< val-beg val-end))
          (put-text-property beg val-beg 'invisible 'org-modern)
          (when nl-beg
            (put-text-property nl-beg nl-end 'line-spacing 0.45)))
         ;; Align `#+date:'/`#+author:'/`#+email:'/`#+subtitle:' padding spaces
         ;; in monospace and strip noisy outer timestamp brackets on `#+date:'.
         ((and (member key '("date" "author" "email" "subtitle"))
               (memq 'org-document-info-keyword faces))
          (when (< sp-beg sp-end)
            (put-text-property sp-beg sp-end 'face 'org-document-info-keyword))
          (when (and (string= key "date")
                     (> (- val-end val-beg) 2)
                     (let ((open (char-after val-beg))
                           (close (char-after (1- val-end))))
                       (or (and (eq open ?<) (eq close ?>))
                           (and (eq open ?\[) (eq close ?\])))))
            (put-text-property val-beg (1+ val-beg) 'invisible 'org-modern)
            (put-text-property (1- val-end) val-end 'invisible 'org-modern)))
         ;; Give Denote metadata values the same softer value face as `#+date:'.
         ((and (member key '("identifier" "signature"))
               (memq 'org-meta-line faces)
               (< val-beg val-end))
          (put-text-property val-beg val-end 'face 'org-document-info))))))
  nil)

(defconst pet/org-padding-font-lock-keywords
  '((pet/org-pad-inline-code)
    (pet/org-pad-src-blocks)
    (pet/org-clean-heading-dates)
    (pet/org-clean-frontmatter))
  "Font-lock keywords polishing Org inline code, blocks, headings, and metadata.")

(defun pet/org-modern-padding-setup ()
  "Attach or remove Org visual padding keywords alongside `org-modern-mode'."
  (unless (string-prefix-p " *org-src-fontification:" (buffer-name))
    (if org-modern-mode
        (progn
          (make-local-variable 'font-lock-extra-managed-props)
          (add-to-list 'font-lock-extra-managed-props 'line-height)
          (add-to-list 'font-lock-extra-managed-props 'line-spacing)
          (font-lock-add-keywords nil pet/org-padding-font-lock-keywords 'append))
      (font-lock-remove-keywords nil pet/org-padding-font-lock-keywords))
    (font-lock-flush)))

(use-package org-modern
  :hook ((org-mode . org-modern-mode)
         (org-modern-mode . pet/org-modern-padding-setup)
         (org-agenda-finalize . org-modern-agenda))
  :custom
  (org-modern-star 'fold)
  (org-modern-fold-stars '(("▸" . "▾")))
  (org-modern-hide-stars 'leading)
  (org-modern-list '((?- . "•") (?+ . "◦") (?* . "–")))
  ;; Rely on Cendre's recessed block background instead of a fringe line so
  ;; centered Olivetti margins stay clean.
  (org-modern-block-fringe nil)
  ;; Show only the language name (aligned with code) and drop the trailing `src'.
  (org-modern-block-name '(("src" " " "") (t . t)))
  (org-modern-keyword t)
  (org-modern-horizontal-rule t)
  ;; Disable org-modern's gray pill timestamps (which shrink date headings below
  ;; body text and draw an artifact border seam).
  (org-modern-timestamp nil)
  :custom-face
  ;; Keep tags and TODO labels in crisp normal-width monospace.
  (org-modern-label ((t (:inherit fixed-pitch :height 0.88 :width normal :weight regular :underline nil))))
  :config
  ;; Heading fonts such as `Inter' lack `▸'/`▾', so without an explicit symbol
  ;; family macOS falls back to a wide CJK/symbol glyph that leaves a large gap
  ;; before the heading text.
  (set-face-attribute 'org-modern-symbol nil
                      :family (if (eq system-type 'darwin) "Menlo" "DejaVu Sans")
                      :height 0.72))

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

;;; Markdown (iA Writer-style dimmed syntax and hanging left gutter)

(defconst pet/markdown-gutter-width 5
  "Left gutter width in `pet/markdown-gutter' columns for hanging markers.")

(defconst pet/markdown-olivetti-extra-columns 4
  "Extra Olivetti columns reserving room for the hanging Markdown gutter.")

(defun pet/markdown-gutter-space (columns)
  "Return a `pet/markdown-gutter' spacer string of COLUMNS spaces."
  (propertize (make-string (max 0 columns) ?\s) 'face 'pet/markdown-gutter))

(defun pet/markdown-set-gutter-line (bol eol pad wrap-cols)
  "Set hanging `line-prefix' (PAD) and `wrap-prefix' (WRAP-COLS) on BOL..EOL."
  (when (< bol eol)
    (add-text-properties
     bol eol
     `(line-prefix ,(pet/markdown-gutter-space pad)
       wrap-prefix ,(pet/markdown-gutter-space wrap-cols)))))

(defun pet/markdown--existing-gutter-pad (bol)
  "Return the current `line-prefix' column count at BOL."
  (let ((prefix (or (get-text-property bol 'line-prefix) line-prefix)))
    (if (stringp prefix) (length prefix) 0)))

(defun pet/markdown--column-at (pos)
  "Return visual column at POS, accounting for tabs."
  (save-excursion
    (goto-char pos)
    (current-column)))

;; Tree-sitter `@capture' names reject `/', so these font-lock handlers use a
;; `pet-markdown--' prefix.
(defun pet-markdown--fontify-frontmatter (node override start end &rest _)
  "Render YAML or TOML frontmatter NODE in compact muted monospace.
OVERRIDE, START, and END follow `treesit-fontify-with-override'."
  (let ((node-beg (treesit-node-start node))
        (node-end (treesit-node-end node)))
    (treesit-fontify-with-override
     node-beg node-end 'pet/markdown-frontmatter-value override start end)
    (save-excursion
      (save-match-data
        (goto-char (max start node-beg))
        (beginning-of-line)
        (let ((limit (min end node-end)))
          (while (< (point) limit)
            (cond
             ((looking-at
               "^[ \t]*\\(?:---\\|\\+\\+\\+\\|\\.\\.\\.\\|\\[\\[?[^]\n]+\\]\\]?\\)[ \t]*$")
              (treesit-fontify-with-override
               (point) (line-end-position)
               'pet/markdown-frontmatter-key override start end))
             ((looking-at "^[ \t]*[[:alnum:]_.-]+[ \t]*[:=]")
              (treesit-fontify-with-override
               (point) (match-end 0)
               'pet/markdown-frontmatter-key override start end)))
            (forward-line 1)))))))

(defun pet-markdown--hang-heading (node override start end &rest _)
  "Hang ATX heading NODE's `#' prefix in the left gutter like iA Writer.
OVERRIDE, START, and END follow `treesit-fontify-with-override'."
  (unless markdown-ts-hide-markup
    (save-excursion
      (goto-char (treesit-node-start node))
      (let* ((bol (line-beginning-position))
             (eol (line-end-position))
             (marker-start (progn (skip-chars-forward " \t" eol) (point)))
             (text-start (progn
                           (skip-chars-forward "#" eol)
                           (skip-chars-forward " \t" eol)
                           (point)))
             (text-col (pet/markdown--column-at text-start)))
        (when (> text-start marker-start)
          (if (string-blank-p (buffer-substring-no-properties bol marker-start))
              (let ((pad (max 0 (- pet/markdown-gutter-width text-col))))
                (treesit-fontify-with-override
                 bol text-start 'pet/markdown-gutter override start end)
                (pet/markdown-set-gutter-line bol eol pad (+ pad text-col)))
            (let ((pad (pet/markdown--existing-gutter-pad bol)))
              (treesit-fontify-with-override
               marker-start text-start 'pet/markdown-gutter override start end)
              (pet/markdown-set-gutter-line bol eol pad (+ pad text-col)))))))))

(defun pet-markdown--hang-list-marker (node override start end &rest _)
  "Hang list marker NODE (`-', `1.') in the left gutter like iA Writer.
OVERRIDE, START, and END follow `treesit-fontify-with-override'."
  (unless markdown-ts-hide-markup
    (save-excursion
      (goto-char (treesit-node-start node))
      (let* ((bol (line-beginning-position))
             (eol (line-end-position))
             (marker-start (progn
                             (skip-chars-forward " \t" (treesit-node-end node))
                             (point)))
             (text-start (progn
                           (goto-char (treesit-node-end node))
                           (skip-chars-forward " \t" eol)
                           (point)))
             (marker-col (pet/markdown--column-at marker-start))
             (text-col (pet/markdown--column-at text-start))
             (marker-cols (- text-col marker-col)))
        (when (> text-start marker-start)
          (if (string-blank-p (buffer-substring-no-properties bol marker-start))
              (let ((pad (max 0 (- pet/markdown-gutter-width marker-cols))))
                (treesit-fontify-with-override
                 bol text-start 'pet/markdown-gutter override start end)
                (pet/markdown-set-gutter-line bol eol pad (+ pad text-col)))
            (let ((pad (pet/markdown--existing-gutter-pad bol)))
              (treesit-fontify-with-override
               marker-start text-start 'pet/markdown-gutter override start end)
              (pet/markdown-set-gutter-line bol eol pad (+ pad text-col)))))))))

(defun pet-markdown--hang-list-continuations (node override start end &rest _)
  "Align indented continuation lines inside list item NODE with its text.
OVERRIDE, START, and END follow `treesit-fontify-with-override'."
  (unless markdown-ts-hide-markup
    (save-excursion
      (when-let* ((marker (treesit-node-child node 0))
                  ((string-prefix-p "list_marker_" (treesit-node-type marker))))
        (goto-char (treesit-node-start marker))
        (let* ((item-bol (line-beginning-position))
               (item-eol (line-end-position))
               (marker-start (progn
                               (skip-chars-forward " \t" (treesit-node-end marker))
                               (point)))
               (text-start (progn
                             (goto-char (treesit-node-end marker))
                             (skip-chars-forward " \t" item-eol)
                             (point)))
               (marker-cols (- (pet/markdown--column-at text-start)
                               (pet/markdown--column-at marker-start)))
               (pad (max 0 (- pet/markdown-gutter-width marker-cols))))
          (when (string-blank-p (buffer-substring-no-properties item-bol marker-start))
            (dolist (child (treesit-node-children node))
              (when (equal (treesit-node-type child) "paragraph")
                (let ((limit (min end (treesit-node-end child))))
                  (goto-char (max start (treesit-node-start child)))
                  (beginning-of-line)
                  (while (< (point) limit)
                    (let ((bol (point))
                          (eol (line-end-position)))
                      (when (> bol item-bol)
                        (skip-chars-forward " \t" eol)
                        (let ((indent-end (point)))
                          (when (and (> indent-end bol)
                                     (< indent-end eol)
                                     (not (eq (char-after indent-end) ?>)))
                            (let ((indent-col (current-column)))
                              (treesit-fontify-with-override
                               bol indent-end 'pet/markdown-gutter override start end)
                              (pet/markdown-set-gutter-line
                               bol eol pad (+ pad indent-col)))))))
                    (forward-line 1)))))))))))

(defun pet-markdown--hang-blockquote (node override start end &rest _)
  "Hang blockquote NODE's `>' markers in the left gutter like iA Writer.
OVERRIDE, START, and END follow `treesit-fontify-with-override'."
  (unless markdown-ts-hide-markup
    (save-excursion
      (save-match-data
        (let* ((node-start (treesit-node-start node))
               (first-bol (save-excursion
                            (goto-char node-start)
                            (line-beginning-position)))
               (limit (min end (treesit-node-end node))))
          (goto-char (max start node-start))
          (beginning-of-line)
          (while (< (point) limit)
            (let ((bol (point))
                  (eol (line-end-position)))
              (cond
               ((looking-at "^[ \t]*\\(\\(?:>[ \t]*\\)+\\)")
                (let* ((text-start (match-end 1))
                       (text-col (pet/markdown--column-at text-start))
                       ;; Keep bare `>' separator lines on the same rail as `> '.
                       (pad (max 0 (- pet/markdown-gutter-width 2))))
                  (treesit-fontify-with-override
                   bol text-start 'pet/markdown-gutter override start end)
                  (pet/markdown-set-gutter-line bol eol pad (+ pad text-col))))
               ((and (= bol first-bol)
                     (goto-char node-start)
                     (looking-at "\\(?:>[ \t]*\\)+"))
                (let* ((text-start (match-end 0))
                       (text-col (pet/markdown--column-at text-start))
                       (pad (pet/markdown--existing-gutter-pad bol)))
                  (treesit-fontify-with-override
                   node-start text-start 'pet/markdown-gutter override start end)
                  (pet/markdown-set-gutter-line bol eol pad (+ pad text-col))))))
            (forward-line 1)))))))

(defun pet-markdown--pad-code-span (node _override _start _end &rest _)
  "Replace hidden inline-code backtick NODE with horizontal pill padding."
  (when markdown-ts-hide-markup
    (let* ((beg (treesit-node-start node))
           (end (treesit-node-end node))
           (face (or (remq 'markdown-ts-delimiter
                           (ensure-list (get-text-property beg 'face)))
                     'markdown-ts-code-span)))
      (add-text-properties
       beg end
       `(invisible nil display ,pet/prose-code-padding face ,face)))))

(defun pet-markdown--fence-line-start (delim)
  "Return the start position for styling fenced code block delimiter DELIM.
Starts at the beginning of the line when only whitespace precedes DELIM,
or at DELIM itself to avoid clobbering list or blockquote markers."
  (let ((dstart (treesit-node-start delim))
        (bol (line-beginning-position)))
    (if (string-blank-p (buffer-substring-no-properties bol dstart))
        bol
      dstart)))

(defun pet-markdown--pad-code-block (node _override _start _end &rest _)
  "Style fenced code block NODE delimiters into one recessed code slab."
  (let* ((delims (seq-filter
                  (lambda (child)
                    (equal (treesit-node-type child)
                           "fenced_code_block_delimiter"))
                  (treesit-node-children node)))
         (open-delim (car delims))
         (close-delim (cadr delims))
         (lang-node (treesit-search-subtree node "\\`language\\'" nil nil 2)))
    (save-excursion
      (if markdown-ts-hide-markup
          (progn
            (when open-delim
              (goto-char (treesit-node-start open-delim))
              (let* ((beg (pet-markdown--fence-line-start open-delim))
                     (eol (line-end-position))
                     (nl (min (1+ eol) (point-max))))
                (put-text-property beg nl 'face 'markdown-ts-code-block-markup-hidden)
                (if lang-node
                    (let ((lbeg (treesit-node-start lang-node))
                          (lend (treesit-node-end lang-node)))
                      (put-text-property lbeg lend 'invisible nil)
                      (put-text-property lbeg lend 'face 'markdown-ts-language-keyword)
                      (when (< eol (point-max))
                        (put-text-property eol nl 'line-height '(nil . 1.26))))
                  (add-face-text-property beg nl '(:height 0.55))
                  (when (< eol (point-max))
                    (put-text-property eol nl 'line-height '((nil . 1.0) (nil . 1.0)))))))
            (when close-delim
              (goto-char (treesit-node-start close-delim))
              (let* ((beg (pet-markdown--fence-line-start close-delim))
                     (eol (line-end-position))
                     (nl (min (1+ eol) (point-max))))
                (put-text-property beg nl 'face 'markdown-ts-code-block-markup-hidden)
                (add-face-text-property beg nl '(:height 0.55))
                (when (< eol (point-max))
                  (put-text-property eol nl 'line-height '((nil . 1.0) (nil . 1.0)))))))
        ;; Visible-markup mode (iA Writer default): keep fences dimmed in the
        ;; same fixed-pitch recessed slab as the code content.
        (dolist (delim (delq nil (list open-delim close-delim)))
          (goto-char (treesit-node-start delim))
          (let* ((beg (pet-markdown--fence-line-start delim))
                 (eol (line-end-position))
                 (nl (min (1+ eol) (point-max))))
            (put-text-property beg nl 'face '(markdown-ts-language-keyword
                                              markdown-ts-code-block))))))))

(defun pet/markdown-polish-rules ()
  "Return Tree-sitter font-lock rules for iA Writer-style Markdown editing."
  (treesit-font-lock-rules
   :language 'markdown
   :feature 'pet-polish
   :override t
   '([(minus_metadata) (plus_metadata)] @pet-markdown--fontify-frontmatter
     (block_quote) @pet-markdown--hang-blockquote
     [(list_marker_minus)
      (list_marker_plus)
      (list_marker_star)
      (list_marker_dot)
      (list_marker_parenthesis)] @pet-markdown--hang-list-marker
     (list_item) @pet-markdown--hang-list-continuations
     (atx_heading) @pet-markdown--hang-heading
     (fenced_code_block) @pet-markdown--pad-code-block)
   :language 'markdown-inline
   :feature 'pet-polish
   :override t
   '((code_span_delimiter) @pet-markdown--pad-code-span)))

(defun pet/markdown-sync-gutter (&rest _)
  "Sync Markdown gutter prefixes, wrapping, and Olivetti width with markup state."
  (when (and (derived-mode-p 'markdown-ts-mode)
             (not (derived-mode-p 'markdown-ts-view-mode))
             (treesit-parser-list nil 'markdown))
    (if markdown-ts-hide-markup
        (progn
          (kill-local-variable 'line-prefix)
          (kill-local-variable 'wrap-prefix)
          (when (boundp 'olivetti-body-width)
            (kill-local-variable 'olivetti-body-width))
          (unless (bound-and-true-p visual-wrap-prefix-mode)
            (visual-wrap-prefix-mode 1)))
      (when (bound-and-true-p visual-wrap-prefix-mode)
        (visual-wrap-prefix-mode -1))
      (let ((gutter (pet/markdown-gutter-space pet/markdown-gutter-width)))
        (setq-local line-prefix gutter
                    wrap-prefix gutter))
      (when (boundp 'olivetti-body-width)
        (setq-local olivetti-body-width
                    (+ (default-value 'olivetti-body-width)
                       pet/markdown-olivetti-extra-columns))))
    (when (bound-and-true-p olivetti-mode)
      (dolist (win (get-buffer-window-list (current-buffer) nil t))
        (olivetti-set-window win)))))

(defun pet/markdown-polish-setup ()
  "Attach iA Writer gutter, frontmatter, and code rules in `markdown-ts-mode'."
  (when (treesit-parser-list nil 'markdown)
    (make-local-variable 'font-lock-extra-managed-props)
    (dolist (prop '(line-height line-prefix wrap-prefix))
      (add-to-list 'font-lock-extra-managed-props prop))
    ;; Drop `markdown-ts-mode''s frontmatter-only `yaml'/`toml' range rules so
    ;; fenced `yaml'/`toml' code blocks cannot later append rules that clobber
    ;; compact monospace frontmatter; fenced blocks use their own range rule.
    (setq-local treesit-range-settings
                (seq-remove (lambda (rule)
                              (and (consp rule)
                                   (memq (cadr rule) '(yaml toml))))
                            treesit-range-settings))
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when-let* ((parser (overlay-get ov 'treesit-parser))
                  ((overlay-get ov 'treesit-parser-local-p))
                  ((memq (treesit-parser-language parser) '(yaml toml)))
                  (node (treesit-node-at (overlay-start ov) 'markdown))
                  ((treesit-parent-until
                    node
                    (lambda (n)
                      (member (treesit-node-type n)
                              '("minus_metadata" "plus_metadata")))
                    t)))
        (treesit-parser-delete parser)
        (delete-overlay ov)))
    (setq-local treesit-font-lock-settings
                (append (seq-remove (lambda (rule)
                                      (eq (treesit-font-lock-setting-feature rule)
                                          'pet-polish))
                                    treesit-font-lock-settings)
                        (pet/markdown-polish-rules)))
    (unless (seq-some (lambda (level) (memq 'pet-polish level))
                      treesit-font-lock-feature-list)
      (setq-local treesit-font-lock-feature-list
                  (cons (cons 'pet-polish (car treesit-font-lock-feature-list))
                        (cdr treesit-font-lock-feature-list))))
    (treesit-font-lock-recompute-features)
    (pet/markdown-sync-gutter)))

;; Register `markdown-ts-mode' explicitly so `elpa/markdown-mode' pulled in by
;; Forge does not claim Markdown files, and so Eglot can autoload
;; `markdown-ts-view-mode' for hover docs.
(use-package markdown-ts-mode
  :ensure nil
  :commands (markdown-ts-mode markdown-ts-view-mode)
  :mode ("\\.md\\'" "\\.markdown\\'")
  :hook (markdown-ts-mode . pet/markdown-polish-setup)
  :custom
  ;; Keep syntax visible and dimmed like iA Writer; toggle with `C-c C-x C-m'.
  (markdown-ts-hide-markup nil)
  (markdown-ts-ellipsis " ▾")
  (markdown-ts-unordered-list-marker
   '(("• " . "- ") ("◦ " . "- ") ("– " . "- ")))
  :config
  (advice-add 'markdown-ts--set-hide-markup :after #'pet/markdown-sync-gutter))

(use-package olivetti
  :hook (olivetti-mode . pet/markdown-sync-gutter)
  :custom
  ;; 80 columns of the default monospace face hold ~70-72 characters of 1.35x
  ;; Literata (~65-68 inside indented lists); integer width scales with font size.
  (olivetti-body-width 80)
  :bind ("<f9>" . olivetti-mode))

(defun pet/refresh-notes-buffers ()
  "Reapply Org, Markdown, and Olivetti defaults to open buffers."
  (dolist (buf (buffer-list))
    (unless (string-prefix-p " " (buffer-name buf))
      (with-current-buffer buf
        (cond
         ((derived-mode-p 'org-mode)
          (org-restart-font-lock)
          (when (bound-and-true-p org-modern-mode)
            (org-modern-mode -1)
            (org-modern-mode 1))
          (when (bound-and-true-p olivetti-mode)
            (kill-local-variable 'olivetti-body-width)
            (dolist (win (get-buffer-window-list buf nil t))
              (olivetti-set-window win))))
         ((and (derived-mode-p 'markdown-ts-mode)
               (not (derived-mode-p 'markdown-ts-view-mode)))
          (pet/markdown-polish-setup)
          (markdown-ts--apply-ellipsis)
          (markdown-ts--set-hide-markup markdown-ts-hide-markup))
         ((bound-and-true-p olivetti-mode)
          (kill-local-variable 'olivetti-body-width)
          (dolist (win (get-buffer-window-list buf nil t))
            (olivetti-set-window win))))))))

(add-hook 'pet/after-reload-config-hook #'pet/refresh-notes-buffers)

(provide 'pet-notes)
;;; pet-notes.el ends here
