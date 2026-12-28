---
title: "Common Lisp in Emacs"
subtitle: "A Source-First SLY Workflow"
author: "Petar's Emacs Config"
date: "2026-12-28"
geometry: margin=0.7in
fontsize: 12pt
---

# Overview

This guide describes the Common Lisp configuration and the source-first
workflow it supports.

The goal is to stay in source buffers: edit code in `.lisp` files, compile
small changes directly into the running Lisp image, keep the REPL nearby for
quick checks, and use `sly-asdf` for system-level load and test operations.

The configuration lives in:

- `lisp/pet-lisp.el`
- `lisp/pet-editing.el` (`paredit` and `popper` rules)

# Source Buffers Are Primary

Common Lisp development in Emacs works best when the source buffer is the main
place where you work.

Edit a function, macro, class, or method in a `.lisp` file, then compile that
definition straight into the running Lisp image without restarting SBCL.

The core habit is:

```text
C-c C-c
```

That compiles the current top-level form so the running image picks up your
change immediately.

# Indentation and Structural Editing

`lisp/pet-lisp.el` configures Common Lisp indentation and `defsystem`
alignment, and loads `sly-indentation` with SLY:

```elisp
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
```

In `lisp/pet-editing.el`, `paredit-mode` hooks into `lisp-mode` for structural
editing (with `M-s` and `M-?` unbound so Consult search and `xref` work inside
Lisp buffers). The SLY REPL (`sly-mrepl-mode`) uses `electric-pair-local-mode`
(so it never leaks into `paredit-mode` buffers) and `rainbow-delimiters-mode`,
leaving `RET` free to submit forms cleanly.

# SLY Editing Mode

SLY's autoloads activate `sly-editing-mode` in `lisp-mode` buffers without
starting SBCL on open. SLY also defaults to flexible symbol completion
(`sly-flex-completions`), paired with Corfu for in-buffer completion and
Vertico + Orderless + Marginalia + Consult in the minibuffer.

Key bindings in a `.lisp` source buffer:

```text
C-c C-z   start SLY, jump to REPL, or toggle back to source
C-c C-c   compile current top-level form
C-c C-k   compile and load current file
C-c C-r   compile selected region
M-.       jump to definition
M-,       jump back
C-c C-d d describe symbol
C-c C-d h open HyperSpec documentation (rendered in EWW)
C-c M-e   inline incremental macro expansion (sly-macrostep: e/c/q)
C-c C-m   macroexpand one step into a separate buffer
C-c M-m   macroexpand fully
M-n       next compiler note
M-p       previous compiler note
```

# ASDF Project Detection and Commands

`pet/project-find-asdf-system` registers directories containing `.asd` files
with `project.el`, so project commands work even outside a Git repository.

System commands are provided by `sly-asdf` (included in `sly-contribs`):

```text
C-c C-a l   sly-asdf-load-system
C-c C-a t   sly-asdf-test-system
C-c C-a r   sly-asdf-reload-system
```

ASDF still needs to know where your systems live inside SBCL (for example
under `~/common-lisp/`, Quicklisp local projects, or an ASDF source registry).

# REPL Toggle

`C-c C-z` runs `pet/sly-mrepl-dwim`:

- From a source buffer, it starts SLY if disconnected or switches to the MREPL.
- From the MREPL, it returns to the remembered source buffer.

# Popper Integration

In `lisp/pet-editing.el`, `popper-reference-buffers` matches `"^\\*sly-"` so
SLY's support buffers (MREPL, debugger, inspector, xref, traces, compilation,
macroexpansion, and descriptions) open as manageable popups:

```text
C-`     toggle popup
M-`     cycle popups
C-M-`   toggle popup type
```

# Daily Workflow

1. Open a `.lisp` file in a project with an `.asd` file.
2. Press `C-c C-z` to start SBCL and connect SLY, then `C-c C-z` again to return to source.
3. Load the system with `C-c C-a l` at the start of a session or after structural changes.
4. Edit one definition and press `C-c C-c` to update the live image.
5. Compile the whole file with `C-c C-k` when changing macros or package forms.
6. Jump to the REPL with `C-c C-z` for quick experiments and back with `C-c C-z`.
7. Run tests with `C-c C-a t`.
8. Navigate live definitions with `M-.` / `M-,` and search text with `M-s M-g` (`consult-ripgrep`) or `M-s M-l` (`consult-line`).
9. Step through compiler notes with `M-n` / `M-p` and inspect macro expansions with `C-c C-m` / `C-c M-m`.

# Quick Reference

```text
Changed one function?       C-c C-c
Changed several forms?      C-c C-k
Changed system structure?   C-c C-a l
Run tests?                  C-c C-a t
Poke live state?            C-c C-z
Inspect code or docs?       M-. / C-c C-d d / C-c C-d h / C-c C-m
```
