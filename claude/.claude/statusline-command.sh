#!/usr/bin/env bash
i=$(cat)
j() { printf '%s' "$i" | jq -r "$1"; }
E=$(printf '\033')
R="${E}[0m"

k() {
	awk -v n="$1" 'BEGIN{ if(n>=1000000) printf "%.1fM",n/1e6; else if(n>=1000) printf "%.0fk",n/1e3; else printf "%d",n }'
}
col() {
	awk -v p="$1" -v e="$E" 'BEGIN{ if(p>=80) c=31; else if(p>=50) c=33; else c=32; printf "%s[%dm",e,c }'
}
bar() {
	awk -v p="$1" 'BEGIN{ n=int(p/10+0.5); if(n<0) n=0; if(n>10) n=10; s=""; for(i=0;i<10;i++) s=s (i<n ? "█" : "░"); printf "%s",s }'
}

m=$(j '.model.display_name')
cwd=$(j '.workspace.current_dir // .cwd')
case "$cwd" in
"$HOME") dir='~' ;;
"$HOME"/*) dir="~${cwd#"$HOME"}" ;;
*) dir=$cwd ;;
esac
wt=$(j '.workspace.git_worktree // .worktree.name // empty')
used=$(j '.context_window.total_input_tokens // empty')
size=$(j '.context_window.context_window_size // empty')
pct=$(j '.context_window.used_percentage // empty')
f=$(j '.rate_limits.five_hour.used_percentage // empty')
w=$(j '.rate_limits.seven_day.used_percentage // empty')

r="${E}[1;36m${m}${R}"
if [ -n "$pct" ]; then
	r="$r | ctx $(col "$pct")$(bar "$pct") $(printf '%.0f' "$pct")%${R} ($(k "$used")/$(k "$size") tokens)"
fi
if [ -n "$f" ]; then
	r="$r | 5h $(col "$f")$(bar "$f") $(printf '%.0f' "$f")%${R}"
fi
if [ -n "$w" ]; then
	r="$r | 7d $(col "$w")$(bar "$w") $(printf '%.0f' "$w")%${R}"
fi

vm=$(j '.vim.mode // empty')
pill=''
if [ -n "$vm" ]; then
	case "$vm" in
	INSERT) vc=32 ;;
	NORMAL) vc=34 ;;
	VISUAL*) vc=35 ;;
	*) vc=33 ;;
	esac
	pill="${E}[1;7;${vc}m ${vm} ${R} "
fi

# Mirrors Pure's default preprompt: [user@host over SSH] path branch[|action][*] [⇣⇡]
out="$pill"
if [ -n "$SSH_CONNECTION" ]; then
	uc='38;5;242'
	[ "$(id -u)" -eq 0 ] && uc=31
	out="${out}${E}[${uc}m$(id -un)${E}[38;5;242m@$(hostname -s)${R} "
fi
out="${out}${E}[34m${dir}${R}"
g() { git --no-optional-locks -C "$cwd" "$@"; }
if g rev-parse --git-dir >/dev/null 2>&1; then
	b=$(g branch --show-current)
	[ -z "$b" ] && b=$(g rev-parse --short HEAD)
	s=$(g status --porcelain | wc -l | tr -d ' ')
	if [ -n "$wt" ]; then
		top=$(basename "$(g rev-parse --show-toplevel)")
		if [ "$wt" = "$top" ]; then wl=wt; else wl="wt:${wt}"; fi
		out="$out ${E}[35m${wl}${R}"
	fi
	gd=$(g rev-parse --absolute-git-dir)
	a=''
	if [ -d "$gd/rebase-merge" ]; then
		if [ -f "$gd/rebase-merge/interactive" ]; then a=rebase-i; else a=rebase-m; fi
	elif [ -d "$gd/rebase-apply" ]; then
		if [ -f "$gd/rebase-apply/rebasing" ]; then a=rebase; elif [ -f "$gd/rebase-apply/applying" ]; then a=am; else a=am/rebase; fi
	elif [ -f "$gd/MERGE_HEAD" ]; then a=merge
	elif [ -f "$gd/CHERRY_PICK_HEAD" ]; then a=cherry
	elif [ -f "$gd/REVERT_HEAD" ]; then a=revert
	elif [ -f "$gd/BISECT_LOG" ]; then a=bisect
	fi
	out="$out ${E}[38;5;242m${b}${R}"
	[ -n "$a" ] && out="${out}${E}[38;5;242m|${a}${R}"
	[ "$s" -gt 0 ] && out="${out}${E}[38;5;218m*${R}"
	# Arrows use the last fetched upstream; Pure fetches in the background, a statusline shouldn't.
	ab=$(g rev-list --left-right --count 'HEAD...@{upstream}' 2>/dev/null)
	if [ -n "$ab" ]; then
		set -- $ab
		ar=''
		[ "$2" -gt 0 ] && ar='⇣'
		[ "$1" -gt 0 ] && ar="${ar}⇡"
		[ -n "$ar" ] && out="$out ${E}[36m${ar}${R}"
	fi
fi

vl() { printf '%s' "$1" | sed "s/${E}\[[0-9;]*m//g" | LC_ALL=en_US.UTF-8 wc -m | tr -d ' '; }
W="${COLUMNS:-$(tput cols 2>/dev/null)}"
case "$W" in '' | *[!0-9]*) W=120 ;; esac
[ "$W" -gt 0 ] || W=120
pad=$((W - 4 - $(vl "$out") - $(vl "$r")))
[ "$pad" -ge 1 ] || pad=1
printf '%s%*s%s\n' "$out" "$pad" '' "$r"
