#!/bin/sh
# Copy stdin to the clipboard of the terminal the tmux client is running in,
# using OSC 52. Over ssh that is the ssh client machine's clipboard, unlike
# pbcopy, which always writes to the clipboard of the host running tmux.
#
# Writes straight to the client's tty, so it does not depend on tmux's
# set-clipboard or terminal-features settings. The terminal must accept OSC 52.
#
# Nested sessions run in this same server, so an inner client's tty is a pane
# of an outer session. Walk up until the tty is not a pane: at each level take
# the client of that pane's session that most recently had input (the one the
# key was pressed in).
#
# Usage: copy-pipe '$DOTFILES/tmux/tmux-osc52.sh "#{client_tty}"'

tty=$1
[ -n "$tty" ] || exit 1

i=0
while [ $i -lt 10 ]; do
    session=$(tmux list-panes -a -F '#{pane_tty} #{session_name}' |
        awk -v t="$tty" '$1 == t { $1 = ""; sub(/^ /, ""); print; exit }')
    [ -n "$session" ] || break
    outer=$(tmux list-clients -t "$session" -F '#{client_activity} #{client_tty}' |
        sort -rn | awk 'NR == 1 { print $2 }')
    [ -n "$outer" ] || break
    tty=$outer
    i=$((i + 1))
done

printf '\033]52;c;%s\a' "$(base64 | tr -d '\n')" > "$tty"
