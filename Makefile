EMACS ?= emacs
ELISP_FILES := early-init.el init.el $(wildcard lisp/*.el)

.PHONY: check check-files check-compile check-startup check-reload

check: check-files check-compile check-startup check-reload

check-files:
	@for file in $(ELISP_FILES); do \
		$(EMACS) --batch -Q \
			--eval "(progn \
				(require 'checkdoc) \
				(find-file \"$(CURDIR)/$$file\") \
				(check-parens) \
				(let ((checkdoc-diagnostic-buffer \"*checkdoc-errors*\")) \
					(checkdoc-current-buffer t) \
					(when-let* ((buf (get-buffer checkdoc-diagnostic-buffer))) \
						(with-current-buffer buf \
							(let ((text (string-trim (buffer-string)))) \
								(when (string-match-p \"^[^*[:space:]]\" text) \
									(princ text) \
									(terpri) \
									(kill-emacs 1)))))))" \
			|| exit 1; \
	done
	@echo "Elisp syntax and documentation checks passed."

check-compile:
	@for file in $(ELISP_FILES); do \
		$(EMACS) --batch -Q --init-directory "$(CURDIR)" \
			--eval "(progn \
				(require 'bytecomp) \
				(push (expand-file-name \"lisp\" user-emacs-directory) load-path) \
				(if (equal \"$$file\" \"init.el\") \
				    (progn (require 'package) (package-initialize)) \
				  (let ((elpa (expand-file-name \"elpa\" user-emacs-directory))) \
				    (when (file-directory-p elpa) \
				      (dolist (dir (directory-files elpa t \"\\\\\`[^.]\")) \
				        (when (and (file-directory-p dir) \
				                   (not (member (file-name-nondirectory dir) \
				                                '(\"archives\" \"gnupg\")))) \
				          (push dir load-path)))))) \
				(let* ((byte-compile-dest-file-function #'ignore) \
				       (own-warnings nil) \
				       (orig-log byte-compile-log-warning-function) \
				       (byte-compile-log-warning-function \
				        (lambda (string &optional position fill level) \
				          (when (and byte-compile-current-file \
				                     (not (string-match-p \"/elpa/\" byte-compile-current-file)) \
				                     (not (and (equal \"$$file\" \"init.el\") \
				                               (string-match-p \"Package cl is deprecated\" string)))) \
				            (push (format \"%s: %s\" \
				                          (file-relative-name byte-compile-current-file) \
				                          string) \
				                  own-warnings)) \
				          (funcall orig-log string position fill level)))) \
				  (unless (byte-compile-file \"$(CURDIR)/$$file\") \
				    (push (format \"%s: compilation failed\" \"$$file\") own-warnings)) \
				  (when own-warnings \
				    (dolist (w (nreverse own-warnings)) \
				      (princ (concat w \"\\n\"))) \
				    (kill-emacs 1))))" \
			|| exit 1; \
	done
	@echo "Elisp byte-compilation checks passed."

check-startup:
	@$(EMACS) --batch -Q --init-directory "$(CURDIR)" \
		--eval "(let ((errors nil)) \
			(advice-add 'display-warning :after \
			  (lambda (type message &optional level &rest _) \
			    (when (eq level :error) \
			      (push (format \"%s: %s\" type message) errors)))) \
			(load (expand-file-name \"early-init.el\" user-emacs-directory) nil t) \
			(load (expand-file-name \"init.el\" user-emacs-directory) nil t) \
			(run-hooks 'after-init-hook 'emacs-startup-hook) \
			(when errors \
			  (dolist (e (nreverse errors)) \
			    (princ (concat \"Startup error: \" e \"\n\"))) \
			  (kill-emacs 1)))"
	@echo "Clean batch startup passed."

check-reload:
	@$(EMACS) --batch -Q --init-directory "$(CURDIR)" \
		--eval "(let ((errors nil)) \
			(advice-add 'display-warning :after \
			  (lambda (type message &optional level &rest _) \
			    (when (eq level :error) \
			      (push (format \"%s: %s\" type message) errors)))) \
			(load (expand-file-name \"early-init.el\" user-emacs-directory) nil t) \
			(load (expand-file-name \"init.el\" user-emacs-directory) nil t) \
			(run-hooks 'after-init-hook 'emacs-startup-hook) \
			(let ((md-buf (get-buffer-create \"*check-reload-md*\")) \
			      (view-buf (get-buffer-create \"*check-reload-md-view*\"))) \
			  (with-current-buffer md-buf \
			    (insert \"---\\ntitle: \\\"Test\\\"\\n---\\n\\n# Head \`code\`\\n\\n- Item\\n  continuation\\n- > Quoted\\n\\n> Quote\\n>\\n> - Nested\\n\\n\`\`\`yaml\\nkey: \\\"val\\\"\\n\`\`\`\\n\") \
			    (markdown-ts-mode) \
			    (font-lock-ensure) \
			    (when (treesit-parser-list nil 'markdown) \
			      (unless (= olivetti-body-width 84) \
			        (push (format \"first markdown buffer olivetti-body-width: %S\" olivetti-body-width) errors)) \
			      (olivetti-mode -1) \
			      (olivetti-mode 1) \
			      (unless (= olivetti-body-width 84) \
			        (push (format \"markdown olivetti-body-width after <f9> toggle: %S\" olivetti-body-width) errors))) \
			    (pet/reload-config) \
			    (font-lock-ensure) \
			    (when (treesit-parser-list nil 'markdown) \
			      (let ((n (length (seq-filter (lambda (r) (eq (treesit-font-lock-setting-feature r) 'pet-polish)) \
			                                   treesit-font-lock-settings)))) \
			        (unless (= n 2) \
			          (push (format \"markdown pet-polish rules duplicated: %d\" n) errors))) \
			      (goto-char (point-min)) \
			      (search-forward \"title:\") \
			      (unless (eq (get-text-property (match-beginning 0) 'face) 'pet/markdown-frontmatter-key) \
			        (push (format \"frontmatter clobbered by yaml block: %S\" (get-text-property (match-beginning 0) 'face)) errors)) \
			      (dolist (spec '((\"# Head\" 3 5) (\"- Item\" 3 5) (\"  continuation\" 3 5) (\"- > Quoted\" 3 7) (\"> Quote\\n\" 3 5) (\">\\n\" 3 4) (\"> - Nested\" 3 7))) \
			        (goto-char (point-min)) \
			        (search-forward (car spec)) \
			        (goto-char (match-beginning 0)) \
			        (let* ((bol (line-beginning-position)) \
			               (lp (length (get-text-property bol 'line-prefix))) \
			               (wp (length (get-text-property bol 'wrap-prefix)))) \
			          (unless (and (= lp (nth 1 spec)) (= wp (nth 2 spec))) \
			            (push (format \"gutter mismatch on %S: lp=%S wp=%S (want %S %S)\" (car spec) lp wp (nth 1 spec) (nth 2 spec)) errors)))) \
			      (goto-char (point-min)) \
			      (search-forward \"\`code\`\") \
			      (let ((code-pos (match-beginning 0))) \
			        (when (get-text-property code-pos 'display) \
			          (push \"backtick unexpectedly hidden in default iA Writer mode\" errors)) \
			        (markdown-ts-toggle-hide-markup) \
			        (font-lock-ensure) \
			        (unless (and (get-text-property code-pos 'display) \
			                     (member 'markdown-ts-heading-1 (ensure-list (get-text-property code-pos 'face))) \
			                     (null line-prefix) (null wrap-prefix) \
			                     (bound-and-true-p visual-wrap-prefix-mode) \
			                     (= olivetti-body-width 80)) \
			          (push (format \"hidden-markup toggle state wrong: lp=%S vw=%S width=%S\" line-prefix (bound-and-true-p visual-wrap-prefix-mode) olivetti-body-width) errors)) \
			        (pet/reload-config) \
			        (unless (and markdown-ts-hide-markup (null line-prefix) (= olivetti-body-width 80)) \
			          (push \"reload overwrote hidden-markup gutter or width\" errors)) \
			        (markdown-ts-toggle-hide-markup) \
			        (font-lock-ensure) \
			        (unless (and (not markdown-ts-hide-markup) (= (length line-prefix) 5) (not (bound-and-true-p visual-wrap-prefix-mode)) (= olivetti-body-width 84)) \
			          (push \"toggle back to visible markup did not restore gutter\" errors)))) \
			    (unless (equal cursor-type '(bar . 2)) \
			      (push (format \"markdown bar cursor missing: %S\" cursor-type) errors)) \
			    (unless (= (length (alist-get 'fixed-pitch face-remapping-alist)) 2) \
			      (push (format \"markdown fixed-pitch remaps stacked: %S\" face-remapping-alist) errors))) \
			  (with-current-buffer view-buf \
			    (insert \"# Doc\\n\\n\`sym\`\\n\") \
			    (markdown-ts-view-mode) \
			    (pet/reload-config) \
			    (when (or (bound-and-true-p olivetti-mode) (bound-and-true-p variable-pitch-mode) pet/prose-face-remaps line-prefix (not (eq cursor-type t))) \
			      (push \"markdown-ts-view-mode polluted by prose setup or reload\" errors))) \
			  (kill-buffer md-buf) \
			  (kill-buffer view-buf)) \
			(with-current-buffer (find-file-noselect \"$(CURDIR)/README.org\") \
			  (setq-local olivetti-body-width 55) \
			  (setq-local line-spacing '(0.9 . 0.9)) \
			  (pet/reload-config) \
			  (pet/reload-config) \
			  (unless (= olivetti-body-width (default-value 'olivetti-body-width)) \
			    (push (format \"olivetti-body-width did not reset: %S\" olivetti-body-width) errors)) \
			  (when (equal line-spacing '(0.9 . 0.9)) \
			    (push (format \"line-spacing did not reset: %S\" line-spacing) errors)) \
			  (unless (equal cursor-type '(bar . 2)) \
			    (push (format \"org bar cursor missing: %S\" cursor-type) errors)) \
			  (unless (= (length (alist-get 'fixed-pitch face-remapping-alist)) 2) \
			    (push (format \"fixed-pitch face remaps stacked: %S\" face-remapping-alist) errors)) \
			  (when (> (length (alist-get 'fringe face-remapping-alist)) 2) \
			    (push (format \"fringe face remaps leaked: %S\" face-remapping-alist) errors))) \
			(when errors \
			  (dolist (e (nreverse errors)) \
			    (princ (concat \"Reload error: \" e \"\n\"))) \
			  (kill-emacs 1)))"
	@echo "Clean config reload passed."
