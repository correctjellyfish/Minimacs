;;; -*- lexical-binding: t -*-
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   User Interface enhancements/defaults
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Mode line information
(setopt mode-line-collapse-minor-modes nil)        ; nil default; set to `t' to hide minor modes

(setopt x-underline-at-descent-line nil)           ; Prettier underlines
(setopt switch-to-buffer-obey-display-actions t)   ; Make switching buffers more consistent

(setopt show-trailing-whitespace nil)      ; By default, don't underline trailing spaces
(setopt indicate-buffer-boundaries 'left)  ; Show buffer top and bottom in the margin

;; Enable horizontal scrolling
(setopt mouse-wheel-tilt-scroll t)
(setopt mouse-wheel-flip-direction t)

;; Set scroll margin
(setq scroll-margin 2)
(setq scroll-conservatively 101)

;; Tab-line to show buffers as tabs
;; (global-tab-line-mode)

;; These are too personal to prescribe a default; uncomment and
;; configure according to your tastes
(setopt indent-tabs-mode nil) ; Only use spaces to perform indentation
(setopt tab-width 4)

;; Misc. UI tweaks
(blink-cursor-mode -1)                                ; Steady cursor
(pixel-scroll-precision-mode)                         ; Smooth scrolling

;; Makes it easier to repeat commands; `C-x o C-x o' becomes `C-x o o'
;; See https://karthinks.com/software/it-bears-repeating/
(repeat-mode)

;; Display line numbers
(setopt display-line-numbers-width 3)           ; Set a minimum width
(setq display-line-numbers-type 'relative) ; Use relative numbers
(global-display-line-numbers-mode)

;; Show which function in modeline
(which-function-mode t)

;; Nice line wrapping when working with text
(add-hook 'text-mode-hook 'visual-line-mode)

(setopt global-hl-line-sticky-flag 'window) ; Every window gets own hl-line instance

;; Theme setup
(defvar minimacs-theme 'tokyo-night)
(defvar minimacs-writing-theme 'almost-mono-white)
(defvar minimacs-terminal-theme 'tokyo-night)
(use-package tokyo-night
  :straight t
  :config (load-theme 'tokyo-night t t))
;; Light theme for writing
(use-package almost-mono-themes
  :straight t
  :config
  (load-theme 'almost-mono-white t t))
(if (window-system)
    (load-theme minimacs-theme t)
  (load-theme minimacs-terminal-theme t))

;; Help tracking cursor
(use-package beacon
  :straight t
  :config
  (beacon-mode 1))

;; Add icons
(use-package nerd-icons
  :straight (nerd-icons
             :type git
             :host github
             :repo "rainstormstudio/nerd-icons.el"
             :files (:defaults "data"))
  :custom
  (nerd-icons-font-family "FiraCode Nerd Font Mono")
  )


;; Show matching delimiters
(setopt show-paren-delay 0)
(setopt show-paren-mode t)
(setopt show-paren-style 'parenthesis)   ; default is 'parenthesis and just does delimiters
(setopt show-paren-context-when-offscreen 'overlay)

;; Set font if not in terminal (Useful to set nerd font)
(defun font-exists-p (font) (if (null (x-list-fonts font)) nil t))
(when (window-system)
  (cond ((font-exists-p "Fira Code Nerd Font Mono") (set-frame-font "Fira Code Nerd Font Mono:spacing=100" nil t))
	    ((font-exists-p "Courier New") (set-frame-font "Courier New:spacing=100" nil t))))

;; File tree
(use-package treemacs
  :straight t
  :commands treemacs
  :bind (
         :map minimacs-file-keymap ("t" . treemacs))
  )

;; Nicer tabline
(use-package centaur-tabs
  :straight t
  :hook (dashboard-mode . centaur-tabs-local-mode)
  :config
  (setq centaur-tabs-style "chamfer")
  (setq centaur-tabs-set-icons t)
  (setq centaur-tabs-icon-type 'nerd-icons)
  (centaur-tabs-mode t)
  )

;; Nicer modeline
(use-package doom-modeline
  :straight t
  :init (doom-modeline-mode 1))

;; Get a random element of a list
(defun random-element-of-list (items)
  (let* ((size (length items))
         (index (random size)))
    (nth index items)))
(defvar logo-titles (list
                     "Mea Navis Aëricumbens Anguillis Abundat"
                     "Nolite te Bastardes Carborundorum"
                     "Aut iveniam viam aut faciam"
                     "Carpe diem cras"
                     "Noli Timere Messorem"
                     "Ook"
                     "Memento Mori"
                     "Memento Vivere"
                     "Nunc Id Vides, Nunc Ne Vides"
                     "'Hope' is the thing with feathers"
                     )
  )

;; Welcome Screen
(use-package dashboard
  :straight t
  :config
  (setq dashboard-display-icons-p t)     ; display icons on both GUI and terminal
  (setq dashboard-icon-type 'nerd-icons) ; use `nerd-icons' package
  (setq dashboard-set-heading-icons t)
  (setq dashboard-set-file-icons t)
  (setq dashboard-banner-logo-title (random-element-of-list logo-titles))
  (setq dashboard-footer-messages (list (shell-command-to-string "fortune")))
  (setq dashboard-startup-banner (random-element-of-list (directory-files (expand-file-name "images/" user-emacs-directory) t "\\.txt")))
  (setq dashboard-center-content t)
  (setq dashboard-items '((recents   . 5)
                          (bookmarks . 5)
                          (projects  . 5)
                          (registers . 5)))
  (dashboard-setup-startup-hook))

;; Indent guides
(use-package indent-bars
  :straight t
  :hook ((python-ts-mode yaml-mode) . indent-bars-mode))

;; Mark matching parens by color
(use-package rainbow-delimiters
  :straight t
  :hook (prog-mode . rainbow-delimiters-mode))

;; Mark colors in buffers
(use-package rainbow-mode
  :straight t
  :hook (prog-mode . rainbow-mode))
