;;; pet-odin.el --- Odin configuration -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Editing, building, testing and debugging Odin.  The external programs are
;; `odin', `ols' (the language server, which also formats) and, for debugging,
;; `lldb-dap', which ships with Xcode and LLVM.
;;
;;; Code:

(require 'compile)
(require 'pet-lib)
(require 'pet-packages)
(require 'project)

(declare-function eglot-managed-p "eglot")

(defun pet/odin-setup ()
  "Set buffer defaults for Odin code."
  ;; odinfmt indents with tabs; matching it keeps new lines from changing on save.
  (setq-local indent-tabs-mode t)
  ;; Re-indent the line when a closing delimiter is typed.
  (setq-local electric-indent-chars (append "})]" electric-indent-chars))
  ;; An absolute path works from both `compile' and `project-compile'.
  (setq-local compile-command
              (format "odin check %s -no-entry-point"
                      (shell-quote-argument
                       (directory-file-name
                        (file-local-name default-directory))))))

(defun pet/odin-format-and-save ()
  "Format the buffer with the language server, then save it.
This is a command rather than a `before-save-hook' because
`auto-save-visited-mode' also saves whenever Emacs is idle.  Formatting then
would rewrite half-typed code: \"x := 1 +\" gets joined with the next line."
  (interactive)
  (when (eglot-managed-p)
    ;; A formatter failure must never stop the file from being saved.
    (condition-case err
        (eglot-format-buffer)
      (error (message "Saving %s unformatted, ols could not format it: %s"
                      (buffer-name) (error-message-string err)))))
  (save-buffer))

;;; Running and testing

(defun pet/odin--program-directory-p (directory)
  "Return non-nil if an Odin file in DIRECTORY defines the `main' procedure.
The package name says nothing: Odin runs any package that has a `main'."
  (seq-some (lambda (file)
              (with-temp-buffer
                (insert-file-contents file)
                (re-search-forward "^main[ \t]*::[ \t]*proc\\_>" nil t)))
            (directory-files directory t "\\`[^.].*\\.odin\\'")))

(defun pet/odin--program-package ()
  "Return the directory of the program that the current file belongs to.
Odin packages are directories, so from a library package this looks upwards
for the nearest package with a `main' procedure."
  (if-let* ((directory (locate-dominating-file default-directory
                                               #'pet/odin--program-directory-p)))
      (directory-file-name (expand-file-name directory))
    (user-error "No `main' procedure in %s or its parent directories"
                (abbreviate-file-name default-directory))))

(defun pet/odin--project-root ()
  "Return the project root, or the current directory outside a project."
  (if-let* ((project (project-current)))
      (expand-file-name (project-root project))
    default-directory))

(defun pet/odin--compile (command package &rest flags)
  "Run the Odin COMMAND on PACKAGE with FLAGS in a compilation buffer.
It runs from the project root, where programs expect to find their assets."
  (let ((default-directory (pet/odin--project-root))
        (compilation-ask-about-save nil))
    (compile (mapconcat #'shell-quote-argument
                        `("odin" ,command ,(file-local-name package) ,@flags)
                        " "))))

(defun pet/odin-run ()
  "Build and run the program that the current file belongs to."
  (interactive)
  (pet/odin--compile "run" (pet/odin--program-package)))

(defun pet/odin-test ()
  "Run the tests of the package in the current directory."
  (interactive)
  (pet/odin--compile "test"
                     (directory-file-name (expand-file-name default-directory))
                     ;; Print failures as clickable locations, without the
                     ;; progress display that needs a real terminal.
                     "-define:ODIN_TEST_GO_TO_ERROR=true"
                     "-define:ODIN_TEST_FANCY=false"))

;; Odin colors its output.  Turn the escape codes into faces, or they end up
;; in the file names matched below and the locations cannot be opened.
(defun pet/compilation-color-output ()
  "Show terminal colors in compilation buffers.
Grep buffers are left alone: they find their matches by the escape codes."
  (unless (derived-mode-p 'grep-mode)
    (ansi-color-compilation-filter)))
(add-hook 'compilation-filter-hook #'pet/compilation-color-output)

;; Odin reports "path/file.odin(line:column) Error: ...", which none of the
;; built-in patterns match.  Panics and failed tests use the same location.
(add-to-list 'compilation-error-regexp-alist 'odin)
(add-to-list 'compilation-error-regexp-alist-alist
             '(odin "^\\(.+?\\.odin\\)(\\([0-9]+\\):\\([0-9]+\\))\
\\(?: \\(?:Syntax \\)?\\(Warning\\):\\)?"
                    1 2 3 (4)))

(use-package odin-ts-mode
  :vc (:url "https://github.com/Sampie159/odin-ts-mode.git"
       :rev :newest)
  :mode ("\\.odin\\'" . odin-ts-mode)
  :hook ((odin-ts-mode . pet/odin-setup)
         (odin-ts-mode . subword-mode)
         (odin-ts-mode . eglot-ensure))
  :bind (:map odin-ts-mode-map
              ([remap save-buffer] . pet/odin-format-and-save)
              ("C-c C-r" . pet/odin-run)
              ("C-c C-t" . pet/odin-test)))

;; These are defaults: an `ols.json' in the project root overrides them.
(use-feature eglot
  :defer t
  :config
  (add-to-list
   'eglot-server-programs
   '((odin-mode odin-ts-mode)
     . ("ols" :initializationOptions
        ( :enable_checker_on_change t   ; compiler errors without saving first
          :enable_semantic_tokens t     ; color by meaning, not only by syntax
          :enable_snippets t
          :enable_fake_methods t        ; "items." also offers append, len, ...
          :enable_hover_layout t        ; size and alignment of types
          :enable_overload_resolution t ; jump to the overload being called
          :enable_comp_lit_signature_help t ; show fields inside "Type{"
          :enable_inlay_hints_optional_result t))))) ; mark ignored errors

;;; Debugging

(defun pet/odin--debug-binary ()
  "Return where to build the debug binary of the current program.
It lives outside the project so that debugging leaves no files behind."
  (let ((package (pet/odin--program-package)))
    (expand-file-name
     (format "odin-debug/%s-%s"
             (file-name-nondirectory package)
             (substring (md5 package) 0 8))
     temporary-file-directory)))

(defun pet/odin--debug-build-command ()
  "Return the command that builds the current program for debugging."
  (when (file-remote-p default-directory)
    (user-error "Debugging Odin works only on local files"))
  (let ((binary (pet/odin--debug-binary)))
    (make-directory (file-name-directory binary) t)
    (mapconcat #'shell-quote-argument
               (list "odin" "build" (pet/odin--program-package)
                     "-debug" (concat "-out:" binary))
               " ")))

(defun pet/odin--lldb-init-commands ()
  "Return LLDB commands that load Odin's own value formatters.
Without them strings, slices, maps and unions show up as raw structs."
  (vector (format "command script import %S"
                  (expand-file-name "base/runtime/odin_debugger.py"
                                    (car (process-lines "odin" "root"))))))

;; Press C-x C-a to load the debugger's key map, for example
;; C-x C-a b to toggle a breakpoint and C-x C-a d to start debugging.
(use-package dape
  :bind-keymap ("C-x C-a" . dape-global-map)
  :config
  (add-to-list
   'dape-configs
   `(odin
     modes (odin-ts-mode)
     ensure dape-ensure-command
     ;; Xcode does not put lldb-dap on PATH, but xcrun finds it.
     ,@(if (pet/is-mac)
           '(command "xcrun" command-args ("lldb-dap"))
         '(command "lldb-dap"))
     command-cwd pet/odin--project-root
     compile pet/odin--debug-build-command
     :type "lldb-dap"
     :cwd pet/odin--project-root
     :program pet/odin--debug-binary
     :initCommands pet/odin--lldb-init-commands)))

(provide 'pet-odin)
;;; pet-odin.el ends here
