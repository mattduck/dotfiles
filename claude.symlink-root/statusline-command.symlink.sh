#!/usr/bin/env bash
input=$(cat)

{ read -r cwd; read -r model; read -r tokens; read -r cost; } < <(echo "$input" | jq -r '.cwd, .model.display_name,
    ((.context_window.total_input_tokens // 0) + (.context_window.total_output_tokens // 0)),
    (.cost.total_cost_usd // 0)')

# Colors -- $'' so these hold real ESC bytes and interpolate safely with %s
white=$'\033[0;97m'
grey=$'\033[0;90m'
cyan=$'\033[0;36m'
reset=$'\033[0m'

parts=("${cyan}${model}${reset}")

# [project] from the git root's own name (a worktree reports its own top dir),
# and the cwd relative to it -- so the path segments never repeat the project
git_root=$(git -C "$cwd" --no-optional-locks rev-parse --show-toplevel 2>/dev/null)
if [ -n "$git_root" ]; then
    parts+=("${white}[$(basename "$git_root")]${reset}")
    rel="${cwd#"$git_root"}"
    rel="${rel#/}"
else
    rel="$cwd"
fi

# (last up to 3 segments) -- omitted entirely at the root
if [ -n "$rel" ]; then
    short_path=$(echo "$rel" | awk -F'/' '{n=NF; if(n>=3) print $(n-2)"/"$(n-1)"/"$n; else print $0}')
    parts+=("${white}(${short_path})${reset}")
fi

git_branch=$(git -C "$cwd" --no-optional-locks symbolic-ref --short HEAD 2>/dev/null)
[ -n "$git_branch" ] && parts+=("${grey}${git_branch}${reset}")

# Tokens used this session (input + output), human-readable: 950, 12k, 1.2M
if [ "${tokens:-0}" -gt 0 ] 2>/dev/null; then
    human=$(awk -v n="$tokens" 'BEGIN {
        if (n >= 1000000) printf "%.1fM", n/1000000
        else if (n >= 1000) printf "%dk", n/1000
        else printf "%d", n
    }')
    parts+=("${white}${human}${reset}")
fi

# Session cost so far (an estimate), next to the token count
if awk -v c="${cost:-0}" 'BEGIN { exit !(c > 0) }'; then
    parts+=("${white}$(printf '$%.2f' "$cost")${reset}")
fi

# Prompt cache: the main session caches for 1h from its last API call, and
# each call restarts the hour. Past that, the next message rewrites the whole
# context at 2x. Shown as the clock time it goes cold, because the line isn't
# redrawn while the session sits idle; "cold" once that time has passed.
transcript=$(echo "$input" | jq -r '.transcript_path // empty')
if [ -f "$transcript" ]; then
    read -r left cold_at < <(tail -n 300 "$transcript" | jq -rs --argjson now "$(date +%s)" '
        [.[] | select(.type == "assistant" and (.isSidechain | not)) | .timestamp] | last // empty
        | sub("\\.[0-9]+Z$"; "Z") | fromdateiso8601 + 3600
        | "\((. - $now) / 60 | floor) \(strflocaltime("%H:%M"))"' 2>/dev/null)
    if [ -n "$left" ]; then
        yellow=$'\033[0;33m'
        red=$'\033[0;31m'
        if [ "$left" -lt 0 ]; then
            parts+=("${red}cache cold${reset}")
        elif [ "$left" -lt 10 ]; then
            parts+=("${yellow}cache→${cold_at}${reset}")
        else
            parts+=("${grey}cache→${cold_at}${reset}")
        fi
    fi
fi

printf '%s\n' "${parts[*]}"
