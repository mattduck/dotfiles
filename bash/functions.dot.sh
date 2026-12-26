# Reload dotfiles environment
function ,dotfiles-reload {
    source "$DOTFILES/activate.sh"
    bind -f "$DOTFILES/inputrc.symlink"
}

# Show env
function ,env {
    env | sort | fzf --exact | tee /dev/tty | pbcopy
    echo "Copied to clipboard"
}

# show history without numbers
function ,history {
    history | awk '{$1="";print substr($0,2)}' | fzf --exact | tee /dev/tty | pbcopy
    echo "Copied to clipboard"
}

# Shows the source of a function
function ,which-function {
    shopt -s extdebug
    declare -F "$@"
    shopt -u extdebug
}

# Use basic ANSI colours for Codex, matching clawde.
function ,codex {
    COLORTERM=ansi TERM=xterm command codex "$@"
}

# Run Claude through clawde.
function ,claude {
    command clawde "$@"
}
