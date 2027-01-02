;;; -*- lexical-binding: t -*-
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Editing
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Turn on hideshow in prog-mode
(add-hook 'prog-mode-hook (lambda () (hs-minor-mode t)))

;; Better Undo
(use-package vundo
  :straight t
  :bind (:map minimacs-utils-keymap
              ("u" . vundo)))

;; Remove Whitespace
(use-package ws-butler
  :straight (:host github
                   :repo "lewang/ws-butler"
                   :branch "master")
  :hook (prog-mode . ws-butler-mode))

;; Expand region
(use-package expreg
  :straight t
  :config (setq expreg-restore-point-on-quit t)
  :commands (expreg-expand expreg-contract))

;; Smart parens
(use-package smartparens
  :straight t
  :hook (prog-mode . smartparens-mode)
  :config
  (require 'smartparens-config)
  (defhydra smartparens-hydra ()
    "Smartparens"
    ("f"  sp-forward-sexp "forward")
    ("b"  sp-backward-sexp "backward")
    ("n"  sp-next-sexp "next")
    ("p"  sp-previous-sexp "prev")
    ("d"  sp-down-sexp "down")
    ("u"  sp-up-sexp "up")
    ("s"  sp-forward-slurp-sexp "slurp")
    ("S"  sp-backward-slurp-sexp "slurp back")
    ("e"  sp-forward-barf-sexp "expel")
    ("E"  sp-backward-barf-sexp "expel back")
    ("k"  sp-kill-sexp "kill")
    ("K"  sp-backward-kill-sexp "kill back")
    ("c"  sp-copy-sexp "copy")
    ("C"  sp-backward-copy-sexp "copy back")
    ("q"  sp-split-sexp "split"))
  :bind (:map minimacs-parens-keymap
              ("f" . smartparens-hydra/sp-forward-sexp)
              ("b" . smartparens-hydra/sp-backward-sexp)
              ("n" . smartparens-hydra/sp-next-sexp)
              ("p" . smartparens-hydra/sp-previous-sexp)
              ("d" . smartparens-hydra/sp-down-sexp)
              ("u" . smartparens-hydra/sp-up-sexp)
              ("s" . smartparens-hydra/sp-forward-slurp-sexp)
              ("S" . smartparens-hydra/sp-backward-slurp-sexp)
              ("e" . smartparens-hydra/sp-forward-barf-sexp)
              ("E" . smartparens-hydra/sp-backward-barf-sexp)
              ("k" . smartparens-hydra/sp-kill-sexp)
              ("K" . smartparens-hydra/sp-backward-kill-sexp)
              ("c" . smartparens-hydra/sp-copy-sexp)
              ("C" . smartparens-hydra/sp-backward-copy-sexp)
              ("q" . smartparens-hydra/sp-split-sexp)))

;; TODO Comments
(use-package comment-tags
  :straight t
  :config
  (setq comment-tags-keyword-faces
        `(("TODO" . ,(list :weight 'bold :foreground "#28ABE3"))
          ("NOTE" . ,(list :weight 'bold :foreground "#28ABE3"))
          ("FIXME" . ,(list :weight 'bold :foreground "#DB3340"))
          ("BUG" . ,(list :weight 'bold :foreground "#DB3340"))
          ("HACK" . ,(list :weight 'bold :foreground "#E8B71A"))
          ("KLUDGE" . ,(list :weight 'bold :foreground "#E8B71A"))
          ("XXX" . ,(list :weight 'bold :foreground "#F7EAC8"))
          ("INFO" . ,(list :weight 'bold :foreground "#F7EAC8"))
          ("DONE" . ,(list :weight 'bold :foreground "#1FDA9A"))))
  (setq comment-tags-comment-start-only t
        comment-tags-require-colon nil
        comment-tags-case-sensitive t
        comment-tags-show-faces t
        comment-tags-lighter nil)
  :hook ((prog-mode typst-ts-mode) . comment-tags-mode)
  )

;; Surround
(use-package surround
  :straight t
  :bind-keymap ("M-'" . surround-keymap))

;; Multiple Cursors (Sometimes beacon mode doesn't cut it)
(use-package multiple-cursors
  :straight t
  :config
  (define-key mc/keymap (kbd "<return>") nil)
  :init
  (defhydra minimacs-cursor-hydra ()
    "Multiple cursors"
    ("j" mc/mark-next-like-this "next")
    ("k" mc/mark-previous-like-this "prev")
    ("n" mc/mark-next-like-this-word "next-word")
    ("p" mc/mark-previous-like-this-word "prev-word")
    ("q" mc/mark-pop "pop")
    ("N" mc/skip-to-next-like-this "skip")
    ("P" mc/skip-to-previous-like-this "skip prev")
    ("a" mc/vertical-align-with-space "align"))
  :bind
  (:map minimacs-multicursor-keymap
        ("n" . minimacs-cursor-hydra/mc/mark-next-like-this-word)
        ("p" . minimacs-cursor-hydra/mc/mark-previous-like-this-word)
        ("q" . minimacs-cursor-hydra/mc/mark-pop)
        ("N" . minimacs-cursor-hydra/mc/skip-to-next-like-this)
        ("P" . minimacs-cursor-hydra/mc/skip-to-next-like-this)
        ("s" . mc/edit-beginnings-of-lines)
        ("e" . mc/edit-beginnings-of-lines)
        ("l" . mc/edit-lines)
        ("r" . mc/mark-all-in-region)
        ("a" . minimacs-cursor-hydra/mc/vertical-align)
        ("j" . minimacs-cursor-hydra/mc/mark-next-like-this)
        ("k" . minimacs-cursor-hydra/mc/mark-previous-like-this))
  :commands (mc/mark-next-like-this-word
             mc/mark-previous-like-this-word
             mc/mark-next-like-this-word
             mc/mark-previous-like-this-word
             mc/mark-pop
             mc/skip-to-next-like-this
             mc/skip-to-next-like-this
             mc/edit-beginnings-of-lines
             mc/edit-beginnings-of-lines
             mc/edit-lines
             mc/mark-all-in-region
             mc/vertical-align
             mc/mark-next-like-this
             mc/mark-previous-like-this))

;; Create a hydra for easier creation of cursors


;; Move lines or region
(use-package drag-stuff
  :straight t
  :config
  (drag-stuff-define-keys)
  (drag-stuff-global-mode 1))

;; Various useful functions
(use-package crux
  :straight t
  :bind (
	     ("C-k" . crux-smart-kill-line)
         :map minimacs-utils-keymap
	     ("d" . crux-duplicate-current-line-or-region)
	     ("j" . crux-top-join-line)
         :map minimacs-windows-keymap
	     ("t" . crux-transpose-windows)
         :map minimacs-buffer-keymap
	     ("R" . crux-rename-file-and-buffer)
	     ("o" . crux-kill-other-buffers))
  )

;; Various built in settings
(use-package emacs
  :config
  ;; Code folding config
  (setopt hs-display-lines-hidden t)    ; Show number of collapsed lines
  (setq major-mode-remap-alist
        '((yaml-mode . yaml-ts-mode)
          (bash-mode . bash-ts-mode)
          (js2-mode . js-ts-mode)
          (typescript-mode . typescript-ts-mode)
          (json-mode . json-ts-mode)
          (css-mode . css-ts-mode)
          (python-mode . python-ts-mode)
          (java-mode . java-ts-mode))
        )


  ;; Treesitter config

  ;; Enable tree-sitter in all available modes
  (setopt treesit-enabled-modes t)

  ;; Amount to highlight: integer between 1-4; 4 is max highlighting
  (setopt treesit-font-lock-level 3)

  ;; What to do if language grammar not installed: default is `ask';
  ;; other options are `always', and `ask-dir'.
  (setopt treesit-auto-install-grammar 'ask))

;;;;;;;;;;;;;;;;;
;;;  Project   ;;
;;;;;;;;;;;;;;;;;
;; Project management
(use-package project
  :straight (:type built-in))         ; show project name in modeline


;;;;;;;;;;;;;;;;;
;;;  Linting   ;;
;;;;;;;;;;;;;;;;;
(use-package flycheck
  :straight t
  :init
  (setq-default flycheck-disabled-checkers '(r-lintr)) ;; lintr is VERY slow
  :config
  (global-flycheck-mode)
  (flycheck-annotate-mode)
  (global-flycheck-eglot-mode 1)
  :bind (:map minimacs-errors-keymap
              ("n" . flycheck-next-error )
              ("p" . flycheck-previous-error )
              ("e" . flycheck-explain-error-at-point )
              ("l" . flycheck-list-errors )
              ("s" . flycheck-select-checker )
              ("x" . flycheck-buffer )
              ("v" . flycheck-verify-setup )))

;;;;;;;;;;;;;;;;;;;;
;;;  Formatting   ;;
;;;;;;;;;;;;;;;;;;;;
(with-eval-after-load 'language-id
  (add-to-list 'language-id--definitions
               '( "Typst" typst-mode typst-ts-mode)))

(use-package format-all
  :straight t
  :commands (format-all-mode format-all-buffer)
  :bind (:map minimacs-buffer-keymap ("f" . format-all-buffer))
  :config (setq-default format-all-formatters
		                '(("Shell" (shfmt "-i" "4" "-ci"))
		                  ("Markdown" (mdformat))
                          ("Typst" (typstyle "--wrap-text=fill")))))
