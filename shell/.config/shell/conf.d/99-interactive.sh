# Interactive-shell-only setup. Loaded last.

# If not interactive, stop here
case "$-" in
    *i*) ;;
    *) return ;;
esac

# Ctrl+Arrow word navigation in Zsh's line editor.
if [ -n "${ZSH_VERSION-}" ]; then
    bindkey -M emacs '\e[1;5D' backward-word
    bindkey -M emacs '\e[1;5C' forward-word
fi

# Auto-activate default nvm version in interactive shells
if command -v nvm >/dev/null 2>&1; then
    nvm use --silent default >/dev/null 2>&1 || \
        nvm use --silent node >/dev/null 2>&1 || true
fi

if command ls --color=auto -F >/dev/null 2>&1; then
    alias ls='ls --color=auto -F'
    alias la='ls --color=auto -A'
    alias ll='ls --color=auto -alF'
elif command ls -G -F >/dev/null 2>&1; then
    alias ls='ls -G -F'
    alias la='ls -G -A'
    alias ll='ls -G -alF'
fi
alias cls='clear'

alias g='git'
alias gl='git lanes'
alias y='yui'

# might be antiquated
c() {
    echo "c: be more conscious of tokenomics" >&2
    return 1
}
alias cc='claude --dangerously-skip-permissions'

# agents by role, not by tool. AGENT picks which CLI fills the role: claude
# (default) or codex. Set it per shell (export AGENT=codex) or per call (AGENT=codex co).
#   co  thinking: specs and reviews
#   cs  chores: fixes, tests, notes, git
#   cr  coordinator: briefs and dispatch for roundhouse, writes no product code
_agent() {
    local name="$1" role="$2"
    shift 2
    case "${AGENT:-claude}:$role" in
        claude:think) claude --model opus --effort medium "$@" ;;
        claude:chore) claude --model sonnet --effort low "$@" ;;
        claude:coord) claude --model opus --effort medium \
            --append-system-prompt-file ~/den/khinshankhan/roundhouse/lane.0/coordinator.md "$@" ;;
        codex:think) codex --model gpt-6-astra -c model_reasoning_effort=medium "$@" ;;
        codex:chore) codex --model gpt-6.1-sol -c model_reasoning_effort=low "$@" ;;
        # -c parses its value as TOML and falls back to the raw string, which
        # is what a markdown file comes through as
        codex:coord) codex --model gpt-6-astra -c model_reasoning_effort=medium \
            -c "developer_instructions=$(cat ~/den/khinshankhan/roundhouse/lane.0/coordinator.md)" "$@" ;;
        *)
            echo "$name: unknown AGENT '$AGENT' (want claude or codex)" >&2
            return 1 ;;
    esac
}
# drop the old aliases first, or re-sourcing this file in a live zsh expands
# them inside the function definitions below
unalias co cs cr 2>/dev/null
co() { _agent co think "$@"; }
cs() { _agent cs chore "$@"; }
cr() { _agent cr coord "$@"; }

alias x='codex'
alias xx='codex --approval-mode full-auto'

alias o='opencode'

# validate the ghostty config before reloading it with ctrl+shift+,
# a broken config fails quietly -- ghostty keeps the last good values and only
# logs the error, so a typo just looks like the reload didn't take
if command -v ghostty >/dev/null 2>&1; then
    ghostty-validate() {
        local cfg="${1:-$HOME/dotfiles/ghostty/.config/ghostty/config}"
        if [ ! -f "$cfg" ]; then
            echo "ghostty-validate: no config at $cfg" >&2
            return 1
        fi
        # the =path form is required. with a space, ghostty 1.3.1 ignores the
        # path and exits 0 on anything, so a broken file looks fine
        if ghostty +validate-config --config-file="$cfg" 2>&1; then
            echo "ghostty-validate: ok -- $cfg"
        else
            echo "ghostty-validate: invalid -- $cfg" >&2
            return 1
        fi
    }
fi

# Prompt: starship if installed, else a plain built-in fallback. The fallback
# only matters on a fresh machine before nix installs starship.
if [ -n "${BASH_VERSION-}" ]; then
    if command -v starship >/dev/null 2>&1; then
        eval "$(starship init bash)"
    else
        # \u user, \h host, \W cwd basename
        PS1='[\u@\h \W] \$ '
    fi
fi

if [ -n "${ZSH_VERSION-}" ]; then
    if command -v starship >/dev/null 2>&1; then
        eval "$(starship init zsh)"
    else
        # %n user, %m host, %1~ cwd basename
        PROMPT='[%n@%m %1~] %# '
    fi
fi

# direnv – auto-reload .envrc on cd
if command -v direnv >/dev/null 2>&1; then
    if [ -n "${BASH_VERSION-}" ]; then
        eval "$(direnv hook bash)"
    elif [ -n "${ZSH_VERSION-}" ]; then
        eval "$(direnv hook zsh)"
    fi
fi

# mise – re-resolve tool versions on cd
if command -v mise >/dev/null 2>&1; then
    if [ -n "${BASH_VERSION-}" ]; then
        eval "$(mise activate bash)"
    elif [ -n "${ZSH_VERSION-}" ]; then
        eval "$(mise activate zsh)"
    fi
fi
