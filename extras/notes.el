;;; -*- lexical-binding: t -*-
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Notes
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(use-package denote
  :straight t
  :hook (dired-mode . denote-dired-mode)
  :bind
  (:map minimacs-notes-keymap
        ("n" . denote)
        ("t" . denote-type)
        ("r" . denote-rename-file)
        ("l" . denote-link)
        ("b" . denote-backlinks)
        ("d" . denote-dired)
        )
  :config
  (setq denote-directory (expand-file-name "~/Documents/notes/denote/"))

  ;; Automatically rename Denote buffers when opening them so that
  ;; instead of their long file name they have, for example, a literal
  ;; "[D]" followed by the file's title.  Read the docstring of
  ;; `denote-rename-buffer-format' for how to modify this.
  (denote-rename-buffer-mode 1))

(use-package denote-data
  :straight t
  :init
  ;; Here add any symbols you have modified which you want the cache to be aware of.
  (setq denote-data-asynchronous-build-variables-extra nil)
  :config
  (denote-data-mode 1))

(use-package consult-denote
  :straight t
  :bind (:map minimacs-notes-keymap
              ("f" . consult-denote-find)
              ("g" . consult-denote-grep))
  :config
  (consult-denote-mode 1))

(use-package denote-markdown
  :straight t
  ;; Bind these commands to key bindings of your choice.
  :commands ( denote-markdown-convert-links-to-file-paths
              denote-markdown-convert-links-to-denote-type
              denote-markdown-convert-links-to-obsidian-type
              denote-markdown-convert-obsidian-links-to-denote-type ))

(use-package denote-menu
  :straight t
  :bind (:map minimacs-notes-keymap
              ("m" . list-denotes)
              :map denote-menu-mode-map
              ("/ k" . denote-menu-filter-by-keyword)
              ("/ f" . denote-menu-filter)
              ("/ c" . denote-menu-clear-filters)
              ("/ o" . denote-menu-filter-by-out-keyword)))
