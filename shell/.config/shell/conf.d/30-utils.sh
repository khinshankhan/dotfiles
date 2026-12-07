# Cross-platform command shims.
#
# These stay as functions (not PATH executables) because they OVERRIDE existing
# commands of the same name to add Linux fallbacks. Making them executables would
# shadow the real pbcopy/pbpaste on PATH and break tools that resolve them by
# absolute path. They also rely on command_path (a sourced helper) to find the
# real binary while skipping this function.
#
# Standalone tools that just do-a-thing-and-exit (chown-me, img-compare,
# img-overlay-src) are PATH executables in shell/.local/bin/.

# Copy stdin to the clipboard using the native macOS tool or a Linux fallback.
pbcopy() {
    local copy_cmd

    if copy_cmd="$(command_path pbcopy)"; then
        "$copy_cmd"
    elif [ -n "${WAYLAND_DISPLAY-}${WAYLAND_SOCKET-}" ] && copy_cmd="$(command_path wl-copy)"; then
        "$copy_cmd"
    elif [ -n "${DISPLAY-}" ] && copy_cmd="$(command_path xclip)"; then
        "$copy_cmd" -selection clipboard
    elif [ -n "${DISPLAY-}" ] && copy_cmd="$(command_path xsel)"; then
        "$copy_cmd" --clipboard --input
    else
        echo "no clipboard copy command found (tried pbcopy, wl-copy, xclip, xsel)" >&2
        return 127
    fi
}

# Print clipboard contents using the native macOS tool or a Linux fallback.
pbpaste() {
    local paste_cmd

    if paste_cmd="$(command_path pbpaste)"; then
        "$paste_cmd"
    elif [ -n "${WAYLAND_DISPLAY-}${WAYLAND_SOCKET-}" ] && paste_cmd="$(command_path wl-paste)"; then
        "$paste_cmd"
    elif [ -n "${DISPLAY-}" ] && paste_cmd="$(command_path xclip)"; then
        "$paste_cmd" -selection clipboard -o
    elif [ -n "${DISPLAY-}" ] && paste_cmd="$(command_path xsel)"; then
        "$paste_cmd" --clipboard --output
    else
        echo "no clipboard paste command found (tried pbpaste, wl-paste, xclip, xsel)" >&2
        return 127
    fi
}

# Print " -> <real path>" (like ls -l) when a location is a symlink, plus any
# trailing :line. Prints nothing otherwise.
_wat_link() {
    local loc="${1-}" file line real

    file="${loc%:[0-9]*}"
    [ "$file" != "$loc" ] && line="${loc#"$file"}"
    [ -L "$file" ] || return 0
    real="$(readlink -f "$file" 2>/dev/null)" || return 0
    [ -n "$real" ] && printf ' -> %s%s' "$real" "${line-}"
}

# wat: "wat is this?" -- show what a name is and where it is defined: alias,
# function, or script.
# Default prints a header (kind and location) then the definition.
#   wat -p <cmd>   location only (bare path, scriptable: $EDITOR "$(wat -p foo)")
#   wat -c <cmd>   definition only (like cat)
#
# This is a function, not a PATH script, on purpose: a script runs in a child
# process that does not inherit your aliases or functions, so it could never
# find them. As a function it runs inside the current shell and can ask it what
# a name is (whence/type), where a function came from (functions_source /
# declare -F), and print an alias. Cost: it only exists in shells that sourced
# conf.d, so it is not available to cron, other scripts, or xargs.
wat() {
    local mode=both name kind loc label

    local arg
    name=""
    for arg in "$@"; do
        case "$arg" in
            -p) mode=where ;;
            -c) mode=cat ;;
            -*) echo "usage: wat [-p|-c] <command>" >&2; return 2 ;;
            *)
                if [ -n "$name" ]; then
                    echo "usage: wat [-p|-c] <command>" >&2
                    return 2
                fi
                name="$arg"
                ;;
        esac
    done

    if [ -z "$name" ]; then
        echo "usage: wat [-p|-c] <command>" >&2
        return 2
    fi

    if [ -n "${ZSH_VERSION-}" ]; then
        kind="$(whence -w "$name" 2>/dev/null)"
        kind="${kind##*: }"
        case "$kind" in
            command) kind=file ;;
            none) kind="" ;;
        esac
    else
        kind="$(type -t "$name" 2>/dev/null)"
    fi

    case "$kind" in
        alias)
            loc="$(grep -HnE "^[[:space:]]*alias[[:space:]]+${name}=" "$HOME"/.config/shell/conf.d/*.sh "$HOME/.zshrc" "$HOME/.bashrc" 2>/dev/null | head -n 1)"
            loc="${loc%:*}"
            ;;
        function)
            if [ -n "${ZSH_VERSION-}" ]; then
                loc="${functions_source[$name]-}"
            else
                loc="$(shopt -s extdebug; declare -F "$name" | awk '{print $3 ":" $2}')"
            fi
            ;;
        file)
            loc="$(command -v "$name")"
            ;;
        "")
            echo "wat: $name: not found" >&2
            return 1
            ;;
        *)
            loc=""
            ;;
    esac

    if [ "$mode" = where ]; then
        [ -n "$loc" ] || { echo "wat: $name: $kind has no file location" >&2; return 1; }
        echo "$loc"
        return 0
    fi

    if [ "$mode" = both ]; then
        label="$kind"
        [ "$kind" = file ] && label=script
        echo "$label${loc:+ at $loc}$(_wat_link "$loc")"
    fi

    case "$kind" in
        alias) alias "$name" ;;
        function)
            if [ -n "${ZSH_VERSION-}" ]; then whence -f "$name"; else declare -f "$name"; fi
            ;;
        file) cat "$loc" ;;
        *)
            if [ "$mode" = cat ]; then
                echo "wat: $name: $kind has no source to show" >&2
                return 1
            fi
            ;;
    esac
}
