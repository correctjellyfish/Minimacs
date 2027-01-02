;;; -*- lexical-binding: t -*-
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Language Modes
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(use-package markdown-mode
  :straight t
  :hook ((markdown-mode . visual-line-mode))
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.md\\'" . markdown-mode))
  :config (setq markdown-command "marked")
  )

(use-package yaml-mode
  :straight t
  :mode ("\\.yaml\\'"
	 "\\.yml\\'")
  )

(use-package json-mode
  :straight t
  :mode ("\\.json\\'"
	 "\\.jsonc\\'")
  )

;; CSV
(use-package csv-mode
  :straight t
  :mode ("\\.csv\\'"
	 "\\.tsv\\'")
  )

;; Rust
(use-package rust-mode
  :straight t
  :hook (rust-mode . lsp)
  )

;; Java
(use-package java-ts-mode
  :straight nil
  :mode "\\.java\\'")

;; Clojure
(use-package clojure-mode
  :straight t
  :hook (clojure-mode . lsp)
  :mode ("\\.clj\\'")
  )

;; Common lisp
(use-package sly
  :straight t
  :config
  (setq sly-lisp-implementations
      '((sbcl ("sbcl") :coding-system utf-8-unix)
        (qlot ("qlot" "exec" "sbcl") :coding-system utf-8-unix)))
  :mode ("\\.lisp\\'"))

;; Go-ts-mode (built-in)
(use-package go-ts-mode
  :straight (:type built-in)
  :mode "\\.go\\'"
  :config (require 'dap-dlv-go))

;; Nushell
(use-package nushell-ts-mode
  :straight (:type git :host github :repo "herbertjones/nushell-ts-mode")
  :mode "\\.nu\\'")



;; Typst
(use-package typst-ts-mode
  :straight (:host codeberg :repo "meow_king/typst-ts-mode"
             :branch "main")
  :mode "\\.typ\\'"
  )

;; Meson
(use-package meson-mode
  :straight t
  :mode "meson.build\\'")

;; Justfile
(use-package just-mode
  :straight t
  :mode "justfile\\'")

;; R
(defun my/insert-R-pipe ()
  "Insert '|>' at point, moving point forward."
  (interactive)
  (insert "|>"))

(defun my/insert-R-assignment ()
  "Insert '<-' at point, moving point forward."
  (interactive)
  (insert "<-"))

(use-package ess
  :straight t
  :mode ("\\.[rR]\\'" . ess-r-mode)
  :config
  (keymap-global-set "C-c >" #'my/insert-R-pipe)
  (keymap-global-set "C-c -" #'my/insert-R-assignment)
  )

;; Major mode for OCaml programming
(use-package neocaml
  :straight t)

;; Integrate ocaml-lsp with eglot
(use-package ocaml-eglot
  :straight t
  :after neocaml
  :hook
  (neocaml-base-mode . ocaml-eglot-mode)
  (ocaml-eglot-mode . eglot-ensure))

;; Zig programming language
(use-package zig-mode
  :straight t
  :mode ("\\.zig\\'" "\\.zon\\'"))
