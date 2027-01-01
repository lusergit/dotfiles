# Shell-wide environment
export EDITOR="emacsclient -c"
export ERL_AFLAGS="-kernel shell_history enabled"
export GOPATH="$HOME/go"
export GEM_HOME="$HOME/.gems"

# Homebrew
for _brew_bin in /home/linuxbrew/.linuxbrew/bin/brew /opt/homebrew/bin/brew; do
    if [[ -x "$_brew_bin" ]]; then
        eval "$("$_brew_bin" shellenv)"
        break
    fi
done
unset _brew_bin

# User-installed tools. Nonexistent directories are ignored.
_user_paths=(
    "$HOME/.local/bin"
    "$HOME/.opencode/bin"
    "$HOME/.humanlog/bin"
    "$HOME/.gems/bin"
    "$HOME/.nimble/bin"
    "$HOME/.cabal/bin"
    "$HOME/.ghcup/bin"
    "$HOME/.cargo/bin"
    "$HOME/.local/bin"
    "$GOPATH/bin"
)
for ((_i = ${#_user_paths[@]} - 1; _i >= 0; _i--)); do
    _dir="${_user_paths[_i]}"
    [[ -d "$_dir" ]] || continue
    case ":$PATH:" in
        *":$_dir:"*) ;;
        *) PATH="$_dir:$PATH" ;;
    esac
done
unset _user_paths _i _dir

# ASDF shims need to precede version-managed executables.
_asdf_shims="${ASDF_DATA_DIR:-$HOME/.asdf}/shims"
if [[ -d "$_asdf_shims" ]]; then
    case ":$PATH:" in
        *":$_asdf_shims:"*) ;;
        *) PATH="$_asdf_shims:$PATH" ;;
    esac
fi
unset _asdf_shims

export PATH

# Interactive shell setup
if [[ $- == *i* ]]; then
    if command -v starship >/dev/null 2>&1; then
        eval "$(starship init bash)"
    fi

    if command -v atuin >/dev/null 2>&1; then
        eval "$(atuin init bash)"
    fi

    if command -v tty >/dev/null 2>&1; then
        _tty_name="$(command tty 2>/dev/null)"
        if [[ -n "$_tty_name" ]]; then
            export GPG_TTY="$_tty_name"
        fi
        unset _tty_name
    fi
fi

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
if [[ "${INSIDE_EMACS:-}" == "ghostel" ]]; then
    # Open a file in Emacs from the terminal
    e() {
        ghostel_cmd find-file-other-window "$@"
    }

    # Open dired in another window
    dow() {
        ghostel_cmd dired-other-window "$@"
    }

    # Open magit for the current directory
    gst() {
        ghostel_cmd magit-status-setup-buffer "$PWD"
    }
fi

# Open a PR for a jj change
open_pr() {
    local change="$1"
    local bookmark description header body

    jj git push -c "$change"
    bookmark="$(jj show "$change" --template 'remote_bookmarks' --no-patch | sd '\s+' '\n' | rg '^push-' | head -n 1 | sd '\@.*' '')"
    description="$(jj show "$change" --template 'description' --no-patch)"
    header="$(printf '%s\n' "$description" | head -n 1)"
    body="$(printf '%s\n' "$description" | tail -n +2 | rg -v '^[\w\-]+:\s' | rg --multiline --multiline-dotall '\s*([^\s].*[^\s]\n)\s*' -r '$1')"
    gh pr create --base "$2" --body "$body" --title "$header" --head "lusergit:$bookmark"
}

command_not_found_handle() {
    echo "Command not found:" "$@"
    return 127
}
