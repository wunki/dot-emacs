EMACS ?= emacs
ELISP_FILES := early-init.el init.el $(wildcard lisp/*.el)

.PHONY: check check-files check-compile check-startup

check: check-files check-compile check-startup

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
	@$(EMACS) --batch -Q --init-directory "$(CURDIR)" \
		--eval "(progn \
			(require 'bytecomp) \
			(require 'package) \
			(push (expand-file-name \"lisp\" user-emacs-directory) load-path) \
			(package-initialize) \
			(let* ((tmp (make-temp-file \"dot-emacs-bc-\" t)) \
			       (byte-compile-dest-file-function \
			        (lambda (f) \
			          (expand-file-name (concat (file-name-base f) \".elc\") tmp))) \
			       (own-files (append (list \"early-init.el\" \"init.el\") \
			                          (directory-files \"lisp\" t \"[.]el\\\\'\"))) \
			       (own-warnings nil) \
			       (orig-log byte-compile-log-warning-function)) \
			  (let ((byte-compile-log-warning-function \
			         (lambda (string &optional position fill level) \
			           (when (and byte-compile-current-file \
			                      (not (string-match-p \"/elpa/\" byte-compile-current-file)) \
			                      (not (string-match-p \"Package cl is deprecated\" string))) \
			             (push (format \"%s: %s\" (file-relative-name byte-compile-current-file) string) \
			                   own-warnings)) \
			           (funcall orig-log string position fill level)))) \
			    (unwind-protect \
			        (dolist (f own-files) \
			          (unless (byte-compile-file f) \
			            (push (format \"%s: compilation failed\" f) own-warnings))) \
			      (delete-directory tmp t))) \
			  (when own-warnings \
			    (dolist (w (nreverse own-warnings)) \
			      (princ (concat w \"\n\"))) \
			    (kill-emacs 1))))"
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
