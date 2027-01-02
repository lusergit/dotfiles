# Shell-wide environment
set -g fish_greeting
set -gx EDITOR "emacsclient -c"
set -gx ERL_AFLAGS "-kernel shell_history enabled"
set -gx GOPATH "$HOME/go"
set -gx GEM_HOME "$HOME/.gems"

# Homebrew
for brew_bin in /home/linuxbrew/.linuxbrew/bin/brew /opt/homebrew/bin/brew
    if test -x "$brew_bin"
        "$brew_bin" shellenv fish | source
        break
    end
end

# User-installed tools. Nonexistent directories are ignored by fish_add_path.
fish_add_path --global --path --prepend \
    "$HOME/.local/bin" \
    "$HOME/.opencode/bin" \
    "$HOME/.humanlog/bin" \
    "$HOME/.gems/bin" \
    "$HOME/.nimble/bin" \
    "$HOME/.cabal/bin" \
    "$HOME/.ghcup/bin" \
    "$HOME/.cargo/bin" \
    "$HOME/.local/bin" \
    "$GOPATH/bin"

# ASDF shims need to precede version-managed executables.
set -l asdf_shims "$HOME/.asdf/shims"
if set -q ASDF_DATA_DIR
    set asdf_shims "$ASDF_DATA_DIR/shims"
end
fish_add_path --global --path --prepend "$asdf_shims"

# Interactive shell setup
if status is-interactive
    if command -q starship
        starship init fish | source
    end

    if command -q atuin
        atuin init fish | source
    end

    if command -q tty
        set -l tty_name (command tty 2>/dev/null)
        if test -n "$tty_name"
            set -gx GPG_TTY "$tty_name"
        end
    end

    # if command -q gsettings
    #     set -l gtk_theme (command gsettings get org.gnome.desktop.interface gtk-theme 2>/dev/null)
    #     if test "$gtk_theme" = "'adw-gtk3'"
    #         fish_config theme choose modus-operandi
    #     else
    #         fish_config theme choose modus-vivendi
    #     end
    # end
    fish_config theme choose modus-vivendi
end

# Emacs
alias estatus="systemctl --user status emacs"
alias estart="systemctl --user start emacs"
alias estop="systemctl --user stop emacs"
alias erestart="systemctl --user restart emacs"
alias et="emacsclient -t"
alias ec="emacsclient -c"

# eza
alias ls="eza -1lxXh --smart-group --git"
alias la="eza -1lxXha --smart-group --git"

# Terminal integration with Emacs
if test "$INSIDE_EMACS" = ghostel
    # Open a file in Emacs from the terminal
    function e
        ghostel_cmd find-file-other-window $argv
    end

    # Open dired in another window
    function dow
        ghostel_cmd dired-other-window $argv
    end

    # Open magit for the current directory
    function gst
        ghostel_cmd magit-status-setup-buffer (pwd)
    end
end
