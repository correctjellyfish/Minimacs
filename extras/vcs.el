;;; -*- lexical-binding: t -*-
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Version Control
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Magit: best Git client to ever exist
(use-package magit
  :ensure t
  :bind (("C-x g" . magit-status)))

;; Git time-machine (step through git history)
(use-package git-timemachine
             :commands (git-timemachine)
             :bind (:map minimacs-vcs-keymap
                    ("t" . git-timemachine)))

;; Git signs in gutter
(use-package diff-hl
  :ensure t
  :hook (prog-mode . diff-hl-mode)
  :config (diff-hl-margin-mode))
