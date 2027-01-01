;;; -*- lexical-binding: t -*-
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Eglot, the built-in LSP client for Emacs
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(use-package eglot
  :straight (:type built-in)
  ;; Configure hooks to automatically turn-on eglot for selected modes
  :hook
  (((python-ts-mode
     markdown-mode
     typst-ts-mode
     zig-mode
     ess-r-mode) . eglot-ensure))

  :custom
  (eglot-send-changes-idle-time 0.1)
  (eglot-extend-to-xref t)              ; activate Eglot in referenced non-project files

  :config
  ;; Avoid changing line heights if your font is wonky. See
  ;; https://github.com/joaotavora/eglot/discussions/1492
  (setopt eglot-code-action-indicator "h")

  (fset #'jsonrpc--log-event #'ignore)  ; massive perf boost---don't log every event
  ;; Sometimes you need to tell Eglot where to find the language server
  ;; rass is an LSP multiplexer, allowing for more than a single language server per buffer
  (add-to-list 'eglot-server-programs
               '(markdown-mode . ("rass" "--" "marksman" "server" "--" "harper-ls" "--stdio")))
  (add-to-list 'eglot-server-programs
               '(typst-ts-mode . ("rass" "--" "tinymist" "--" "harper-ls" "--stdio")))
  (add-to-list 'eglot-server-programs
               '(ess-r-mode . ("rass" "--" "R" "--no-echo" "-e" "languageserver::run()" "--" "air" "language-server")))

  ;; You can set various options for each language server. For
  ;; example, you can raise the number of completions surfaced by a
  ;; given langauge server to Emacs:
                                        ; (setopt eglot-workspace-configuration
                                        ;  '((haskell (maxCompletions . 100))
                                        ;    (elixir  (maxCompletions . 100))))
  :bind (
         :map minimacs-language-keymap
         ("e" . eglot)
         ("r" . eglot-rename)
         ("a" . eglot-code-actions)
         ("f" . eglot-format-buffer)
         ("h" . eglot-inlay-hints-mode)
         ("d" . xref-find-definitions)
         ("R" . xref-find-references)
         ("i" . imenu)
         )
  )

(use-package eldoc-box
  :straight t
  :hook (eldoc-mode . eldoc-box-hover-at-point-mode)
  :config
  (setq eldoc-box-max-pixel-height (* (line-pixel-height) 30))
  (setq eldoc-box-max-pixel-width (* (window-font-height) 50))
  )



(use-package consult-eglot
  :straight t
  :after (eglot consult)
  :bind (:map minimacs-language-keymap
              ("s" . consult-eglot-symbols)
              ))



;; Function to pin main file for tinymist in Typst projects
(defun tinymist-pin-main ()
  "Pin the current buffer as the main file for tinymist"
  (interactive)
  (require 'jsonrpc)
  (jsonrpc-request
   (eglot-current-server)
   :workspace/executeCommand `(:command "tinymist.pinMain" :arguments [,(buffer-file-name)]))
  )

(keymap-set minimacs-language-keymap "p" 'tinymist-pin-main)
