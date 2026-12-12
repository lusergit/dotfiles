;;; $DOOMDIR/+ui.el -*- lexical-binding: t; -*-

(setq doom-theme nil ;; let autodark manage this
      doom-font (font-spec :family "Cascadia Code PL" :size 16.0 :weight 'semilight)
      display-line-numbers-type 'relative
      custom-safe-themes t)

(use-package! mood-line
  :config (mood-line-mode)
  :custom (mood-line-glyph-alist mood-line-glyphs-ascii))

(use-package! spacious-padding
  :config
  (setq spacious-padding-widths
        '( :internal-border-width 15
           :header-line-width 4
           :mode-line-width 6
           :custom-button-width 3
           :tab-width 4
           :right-divider-width 30
           :scroll-bar-width 8
           :fringe-width 8))
  (spacious-padding-mode 1))

(use-package! auto-dark
  :defer t
  :custom
  (auto-dark-themes '((modus-vivendi) (modus-operandi)))
  :init
  (use-package! modus-themes)
  (load-theme 'modus-operandi)
  (load-theme 'modus-vivendi)
  (auto-dark-mode))

(setq evil-insert-state-cursor 'box)
