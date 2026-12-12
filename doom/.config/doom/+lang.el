;;; $DOOMDIR/+lang.el -*- lexical-binding: t; -*-

(after! lsp-mode
  (lsp-register-client (make-lsp-client
                        :new-connection (lsp-stdio-connection '("expert" "--stdio"))
                        :activation-fn (lsp-activate-on "elixir")
                        :server-id 'expert
                        :priority 10))
  (lsp-register-client (make-lsp-client
                        :new-connection (lsp-stdio-connection '("dexter" "lsp"))
                        :activation-fn (lsp-activate-on "elixir")
                        :server-id 'dexter
                        :priority 20))
  (lsp-register-client (make-lsp-client
                        :new-connection (lsp-stdio-connection '("kotlin-ls"))
                        :activation-fn (lsp-activate-on "kotlin")
                        :server-id 'kotlin-lsp)))

(setopt treesit-font-lock-level 4)

(after! elixir-ts-mode (add-hook 'elixir-ts-mode-hook #'lsp))

(use-package! treesit-auto :config (global-treesit-auto-mode))

(use-package! majutsu)
(use-package! terraform-ts-mode)

(map! :after elixir-ts-mode
      :localleader
      :map elixir-ts-mode-map
      :prefix ("i" . "inf-elixir")
      "i" 'inf-elixir
      "p" 'inf-elixir-project
      "l" 'inf-elixir-send-line
      "r" 'inf-elixir-send-region
      "b" 'inf-elixir-send-buffer
      "R" 'inf-elixir-reload-module)

(use-package! fga-mode)
