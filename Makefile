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
			(with-current-buffer (find-file-noselect \"$(CURDIR)/README.org\") \
			  (setq-local olivetti-body-width 55) \
			  (setq-local line-spacing '(0.9 . 0.9)) \
			  (pet/reload-config) \
			  (pet/reload-config) \
			  (unless (= olivetti-body-width (default-value 'olivetti-body-width)) \
			    (push (format \"olivetti-body-width did not reset: %S\" olivetti-body-width) errors)) \
			  (when (equal line-spacing '(0.9 . 0.9)) \
			    (push (format \"line-spacing did not reset: %S\" line-spacing) errors)) \
			  (unless (= (length (alist-get 'fixed-pitch face-remapping-alist)) 2) \
			    (push (format \"fixed-pitch face remaps stacked: %S\" face-remapping-alist) errors)) \
			  (when (> (length (alist-get 'fringe face-remapping-alist)) 2) \
			    (push (format \"fringe face remaps leaked: %S\" face-remapping-alist) errors))) \
			(let ((md-buf (get-buffer-create \"*check-reload-md*\")) \
			      (view-buf (get-buffer-create \"*check-reload-md-view*\"))) \
			  (with-current-buffer md-buf \
			    (insert \"---\\ntitle: \\\"Test\\\"\\n---\\n\\n# Head \`code\`\\n\\n\`\`\`yaml\\nkey: \\\"val\\\"\\n\`\`\`\\n\") \
			    (markdown-ts-mode) \
			    (font-lock-ensure) \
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
			      (search-forward \"\`code\`\") \
			      (let ((code-pos (match-beginning 0))) \
			        (unless (member 'markdown-ts-heading-1 (ensure-list (get-text-property code-pos 'face))) \
			          (push (format \"code-span padding dropped heading face: %S\" (get-text-property code-pos 'face)) errors)) \
			        (unless (get-text-property code-pos 'display) \
			          (push \"code-span padding display property missing\" errors)) \
			        (markdown-ts-toggle-hide-markup) \
			        (font-lock-ensure) \
			        (when (get-text-property code-pos 'display) \
			          (push \"markdown-ts-toggle-hide-markup did not restore backtick\" errors))) \
			      (pet/reload-config) \
			      (when markdown-ts-hide-markup \
			        (push \"reload overwrote buffer-local markdown-ts-hide-markup toggle\" errors))) \
			    (unless (= (length (alist-get 'fixed-pitch face-remapping-alist)) 2) \
			      (push (format \"markdown fixed-pitch remaps stacked: %S\" face-remapping-alist) errors))) \
			  (with-current-buffer view-buf \
			    (insert \"# Doc\\n\\n\`sym\`\\n\") \
			    (markdown-ts-view-mode) \
			    (pet/reload-config) \
			    (when (or (bound-and-true-p olivetti-mode) (bound-and-true-p variable-pitch-mode) pet/prose-face-remaps) \
			      (push \"markdown-ts-view-mode polluted by prose setup or reload\" errors))) \
			  (kill-buffer md-buf) \
			  (kill-buffer view-buf)) \
			(when errors \
			  (dolist (e (nreverse errors)) \
			    (princ (concat \"Reload error: \" e \"\n\"))) \
			  (kill-emacs 1)))"
	@echo "Clean config reload passed."
