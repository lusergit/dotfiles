;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Configuration is split by topic; order mirrors the original file.
(load! "+ui")          ; appearance, modeline, padding, auto-dark
(load! "+keybindings") ; leader bindings
(load! "+lang")        ; tree-sitter, LSP, elixir, terraform, fga, majutsu
(load! "+terminal")    ; ghostel + consult-ghostel
(load! "+org")         ; org settings
(load! "+email")       ; identity, mu4e, org-msg
