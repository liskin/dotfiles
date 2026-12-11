#!  bash
# shellcheck disable=SC2239

# Ctrl-X Ctrl-L: resolve symlinks in the word before the cursor

function __rsw_compl() {
	local cur REPLY
	_comp_get_words cur # raw word before cursor, quotes intact
	_comp_dequote "$cur" && ((${#REPLY[@]} == 1)) || return
	[[ -e $REPLY || -L $REPLY ]] && REPLY=$(realpath -- "$REPLY" 2>/dev/null) || return
	COMPREPLY=("$REPLY")
	compopt -o filenames -o nospace
}

# route every completion to __rsw_compl
function __rsw_begin() {
	__rsw_saved=$(complete -p)
	complete -r
	complete -D -F __rsw_compl; complete -E -F __rsw_compl; complete -I -F __rsw_compl
}

# put the user's completion specs back
function __rsw_end() {
	complete -r
	eval "$__rsw_saved"
	unset __rsw_saved
}

bind -x '"\C-x\C-^rsw1": __rsw_begin'
bind    '"\C-x\C-^rsw2": complete'
bind -x '"\C-x\C-^rsw3": __rsw_end'
bind    '"\C-x\C-l": "\C-x\C-^rsw1\C-x\C-^rsw2\C-x\C-^rsw3"'
