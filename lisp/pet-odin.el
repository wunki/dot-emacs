;;; pet-odin.el --- Odin editing, running, testing, and debugging -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Editing, building, testing, and debugging Odin.  External tools: `odin',
;; `ols' (language server and formatter), and `lldb-dap' (from Xcode or LLVM).
;; Explicit format-on-save comes from `pet/eglot-format-and-save' in
;; `pet-languages'.
;;
;;; Code:

(require 'treesit)
(require 'use-package)

(defvar compilation-error-regexp-alist)
(defvar compilation-error-regexp-alist-alist)
(defvar dape-configs)
(defvar eglot-server-programs)
(declare-function project-current "project")
(declare-function project-root "project")

;;; Buffer setup

(defun pet/odin--defun-name (node)
  "Return the declaration name for Odin tree-sitter NODE."
  (when-let* ((ident (and node
                          (member (treesit-node-type node)
                                  '("procedure_declaration"
                                    "overloaded_procedure_declaration"
                                    "struct_declaration"
                                    "enum_declaration"
                                    "union_declaration"
                                    "bit_field_declaration"
                                    "const_declaration"))
                          (treesit-search-subtree node "\\`identifier\\'" nil nil 1))))
    (treesit-node-text ident t)))

(defun pet/odin-setup ()
  "Configure buffer-local defaults for Odin source files."
  ;; odinfmt indents with tabs; matching it keeps new lines from changing on save.
  (setq-local indent-tabs-mode t)
  ;; Re-indent the line when a closing delimiter is typed.
  (setq-local electric-indent-chars (append "})]" electric-indent-chars))
  ;; Supply declaration names for Imenu/which-function (`odin-ts-mode' leaves
  ;; `treesit-defun-name-function' nil, producing "Anonymous" entries) and
  ;; keep `list'/`sentence' inside the `odin' `treesit-thing-settings' entry.
  (setq-local treesit-defun-name-function #'pet/odin--defun-name
              treesit-thing-settings
              `((odin
                 (defun ,(rx "declaration"))
                 (sexp (not (or (and named
                                     ,(rx bos (or "comment" "block_comment"
                                                  "block" "tagged_block"
                                                  "foreign_block")))
                                (and anonymous
                                     ,(rx (or "{" "}" "[" "]" "(" ")" ","))))))
                 (list ,(rx bos (or "parameters" "default_parameter"
                                    "polymorphic_parameters")
                            eos))
                 (sentence ,(rx (or "statement" "clause"))))))
  ;; An absolute path works from both `compile' and `project-compile'.
  (setq-local compile-command
              (format "odin check %s -no-entry-point"
                      (shell-quote-argument
                       (directory-file-name
                        (file-local-name default-directory))))))

;;; Running and testing

(defun pet/odin--program-directory-p (directory)
  "Return non-nil if an Odin file in DIRECTORY defines a `main' procedure."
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
  "Run Odin COMMAND on PACKAGE with FLAGS in a compilation buffer.
Runs from the project root so programs can resolve relative assets."
  (let ((default-directory (pet/odin--project-root))
        (compilation-ask-about-save nil))
    (compile (mapconcat #'shell-quote-argument
                        `("odin" ,command ,(file-local-name package) ,@flags)
                        " "))))

(defun pet/odin-check ()
  "Type-check the Odin package in the current directory."
  (interactive)
  (pet/odin--compile "check"
                     (directory-file-name (expand-file-name default-directory))
                     "-no-entry-point"))

(defun pet/odin-run ()
  "Build and run the Odin program that the current file belongs to."
  (interactive)
  (pet/odin--compile "run" (pet/odin--program-package)))

(defun pet/odin--test-at-point ()
  "Return `package.proc' for the `@(test)' procedure at point, or nil."
  (when-let* ((_ (treesit-parser-list nil 'odin))
              (fn (treesit-parent-until
                   (treesit-node-at (point))
                   (lambda (n) (equal (treesit-node-type n) "procedure_declaration"))
                   t))
              (_ (seq-some
                  (lambda (child)
                    (and (equal (treesit-node-type child) "attributes")
                         (seq-some
                          (lambda (attr)
                            (when-let* ((id (treesit-search-subtree
                                             attr "\\`identifier\\'" nil nil 1)))
                              (equal (treesit-node-text id t) "test")))
                          (treesit-node-children child t))))
                  (treesit-node-children fn t)))
              (name (pet/odin--defun-name fn))
              (pkg-node (treesit-search-subtree
                         (treesit-buffer-root-node 'odin)
                         "\\`package_declaration\\'" nil nil 1))
              (pkg-id (treesit-search-subtree pkg-node "\\`identifier\\'" nil nil 1)))
    (format "%s.%s" (treesit-node-text pkg-id t) name)))

(defun pet/odin-test (&optional single)
  "Run tests for the Odin package in the current directory.
With prefix argument SINGLE, run only the `@(test)' procedure at point."
  (interactive "P")
  (let ((extra-flags
         (when single
           (let ((test-name (pet/odin--test-at-point)))
             (unless test-name
               (user-error "Point is not inside an `@(test)' procedure"))
             (list (concat "-define:ODIN_TEST_NAMES=" test-name))))))
    (apply #'pet/odin--compile "test"
           (directory-file-name (expand-file-name default-directory))
           ;; Emit clickable failure locations without terminal UI.
           "-define:ODIN_TEST_GO_TO_ERROR=true"
           "-define:ODIN_TEST_FANCY=false"
           extra-flags)))

;; Odin reports "path/file.odin(line:column) Error: ...", including panics and
;; failed tests.  Register it once `compile' loads.
(with-eval-after-load 'compile
  (add-to-list 'compilation-error-regexp-alist 'odin)
  (add-to-list 'compilation-error-regexp-alist-alist
               '(odin "^\\(.+?\\.odin\\)(\\([0-9]+\\):\\([0-9]+\\))\
\\(?: \\(?:Syntax \\)?\\(Warning\\):\\)?"
                      1 2 3 (4))))

;;; Major mode and language server

(use-package odin-ts-mode
  :vc (:url "https://github.com/Sampie159/odin-ts-mode.git"
       :rev :newest)
  :mode ("\\.odin\\'" . odin-ts-mode)
  :hook ((odin-ts-mode . pet/odin-setup)
         (odin-ts-mode . subword-mode)
         (odin-ts-mode . eglot-ensure))
  :bind (:map odin-ts-mode-map
              ("C-c C-c" . pet/odin-check)
              ("C-c C-r" . pet/odin-run)
              ("C-c C-t" . pet/odin-test)))

;; Defaults for `ols'; an `ols.json' in the project root overrides them.
(with-eval-after-load 'eglot
  (add-to-list
   'eglot-server-programs
   '((odin-mode odin-ts-mode)
     . ("ols" :initializationOptions
        ( :enable_checker_on_change t
          :enable_semantic_tokens t
          :enable_snippets t
          :enable_fake_methods t
          :enable_hover_layout t
          :enable_overload_resolution t
          :enable_comp_lit_signature_help t
          :enable_inlay_hints_optional_result t)))))

;;; Debugging (Dape + lldb-dap)

(defun pet/odin--debug-binary ()
  "Return the temporary build path for the current program's debug binary."
  (let ((package (pet/odin--program-package)))
    (expand-file-name
     (format "odin-debug/%s-%s"
             (file-name-nondirectory package)
             (substring (md5 package) 0 8))
     temporary-file-directory)))

(defun pet/odin--debug-build-command ()
  "Return the shell command that builds the current program with debug info."
  (when (file-remote-p default-directory)
    (user-error "Debugging Odin works only on local files"))
  (let ((binary (pet/odin--debug-binary)))
    (make-directory (file-name-directory binary) t)
    (mapconcat #'shell-quote-argument
               (list "odin" "build" (pet/odin--program-package)
                     "-debug" (concat "-out:" binary))
               " ")))

(defun pet/odin--lldb-init-commands ()
  "Return LLDB commands that load Odin's value formatters when present."
  ;; Older Intel macOS Odin builds (such as dev-2026-09) omit `odin_debugger.py'.
  (if-let* ((root (car (process-lines "odin" "root")))
            (script (expand-file-name "base/runtime/odin_debugger.py" root))
            ((file-exists-p script)))
      (vector (format "command script import %S" script))
    []))

(with-eval-after-load 'dape
  (add-to-list
   'dape-configs
   `(odin
     modes (odin-ts-mode)
     ensure dape-ensure-command
     ;; Xcode does not put lldb-dap on PATH, but xcrun locates it.
     ,@(if (eq system-type 'darwin)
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
