#!  bash
# shellcheck disable=SC2239

if [[ "$COLORTERM" = "rxvt-xpm" ]]; then
	unset COLORTERM
fi

# if tmux runs in urxvt or Windows Terminal (xterm-256color), use 256 color palette instead of truecolor
if [[ "$TMUX" && "$COLORTERM" = "truecolor" ]]; then
	if [[ "$(tmux display-message -p '#{client_termname}' 2>/dev/null)" == @(rxvt-unicode-256color|xterm-256color) ]]; then
		unset COLORTERM
	fi
fi
