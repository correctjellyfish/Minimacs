;;; -*- lexical-binding: t -*-
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Language Modes
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(use-package markdown-mode
  :straight t
  :hook ((markdown-mode . visual-line-mode)))

(use-package yaml-mode
  :straight t)

(use-package json-mode
  :straight t)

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

;; Java Treesitter Mode
(use-package java-ts-mode
  :straight nil
  :mode "\\.java\\'"
  )

;; Go-ts-mode (built-in)
(use-package go-ts-mode
  :mode "\\.go\\'"
  :config (require 'dap-dlv-go))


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
(use-package tuareg
  :straight t
  :mode (("\\.ocamlinit\\'" . tuareg-mode)))

;; Major mode for editing Dune project files
(use-package dune
  :straight t)

;; Merlin provides advanced IDE features
(use-package merlin
  :straight t
  :config
  (add-hook 'tuareg-mode-hook #'merlin-mode)
  ;; we're using flycheck instead
  (setq merlin-error-after-save nil))

(use-package merlin-eldoc
  :straight t
  :hook ((tuareg-mode) . merlin-eldoc-setup))

;; This uses Merlin internally
(use-package flycheck-ocaml
  :straight t
  :config
  (flycheck-ocaml-setup))

;; Zig programming language
(use-package zig-mode
  :straight t
  :mode ("\\.zig\\'" "\\.zon\\'"))
