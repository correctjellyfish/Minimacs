;;; -*- lexical-binding: t -*-
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Writing
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Citation help
(use-package citar
             :straight t
             :hook (typst-ts-mode . citar-capf-setup)
             :bind (:map minimacs-writing-keymap
                    ("c" . citar-insert-citation))
             )
(use-package citar-typst
             :straight t
             :commands (citar-typst-mode)
             :hook (typst-ts-mode . citar-typst-mode)
             )

;; Focus by dimming text outside of region
(use-package focus
  :commands (focus-mode)
  :straight t
  :config
  (add-to-list 'focus-mode-to-thing '(typst-ts-mode . paragraph))
  (add-to-list 'focus-mode-to-thing '(markdown-mode . paragraph))
  (add-to-list 'focus-mode-to-thing '(text-mode . paragraph)))

(defun my/writeroom (arg)
  "Hook used for writeroom-mode, ARG indicates if entering or leaving."
  (cond
   ((= arg 1)
    (progn
      (setq display-line-numbers nil)
      (visual-line-mode 1)
      (enable-theme minimacs-writing-theme)
      (eldoc-box-hover-mode -1)
      (eldoc-box-hover-at-point-mode -1)
      (focus-mode 1)
      )
    )
   ((= arg -1)
    (progn
      (setq display-line-numbers 'relative)
      (visual-line-mode -1)
      (disable-theme minimacs-writing-theme)
      (eldoc-box-hover-mode 1)
      (eldoc-box-hover-at-point-mode 1)
      (focus-mode -1)
      )
    )
   )
  )

(use-package visual-fill-column
  :defer t
  :straight t)

(use-package writeroom-mode
  :straight t
  :bind (:map minimacs-writing-keymap
              ("z" . writeroom-mode))
  )

;; Spellchecking
(use-package jinx
  :straight t
  :hook ((prog-mode text-mode org-mode markdown-mode) . jinx-mode)
  :bind ("M-$" . jinx-correct))
