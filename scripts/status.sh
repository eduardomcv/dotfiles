#!/usr/bin/env bash
# Reports the kind and link state of every package, plus hidden files, broken links and AGENTS.md mismatches. Read-only.

set -euo pipefail

REPO_ROOT="$(git rev-parse --show-toplevel)"
cd "$REPO_ROOT"

source scripts/lib/os.sh

PROBLEMS=()

DEFAULT_PACKAGES="$(awk '
	/^install_dotfiles/ { inside = 1; sub(/^install_dotfiles/, "") }
	inside { more = /\\$/; gsub(/\\/, ""); print; if (!more) exit }
' scripts/install.sh | xargs)"
OPTIONAL_LINE="$(tr '\n' ' ' <AGENTS.md | grep -oE '[^.:]*optional packages' | head -n 1 || true)"
LEGACY_LINE="$(grep -E 'holds legacy configs' AGENTS.md || true)"

function is_default() {
	[[ " $DEFAULT_PACKAGES " == *" $1 "* ]]
}

# Compares each file with its counterpart under $HOME, so it works for folded and unfolded links.
function link_state() {
	local package="$1" file target
	local linked=0 missing=0 conflicts=0

	while IFS= read -r file; do
		# Stow never links .gitignore files on their own.
		[[ -e "$file" && "${file##*/}" != ".gitignore" ]] || continue
		target="$HOME/${file#"$package"/}"
		if [[ "$target" -ef "$file" ]]; then
			linked=$((linked + 1))
		elif [[ -e "$target" ]]; then
			conflicts=$((conflicts + 1))
		else
			missing=$((missing + 1))
		fi
	done < <(git ls-files --cached --others --exclude-standard -- "$package")

	if ((conflicts > 0)); then
		echo "conflict ($conflicts files differ from the repo's, $linked linked)"
	elif ((linked > 0 && missing > 0)); then
		echo "partly linked ($missing files missing)"
	elif ((linked > 0)); then
		echo "linked"
	else
		echo "not linked"
	fi
}

for dir in */; do
	package="${dir%/}"
	case "$package" in
	scripts | config | docs | legacy) continue ;;
	esac

	if is_default "$package"; then
		kind="default"
		if [[ "$OPTIONAL_LINE" == *"\`$package\`"* ]]; then
			PROBLEMS+=("$package is in install.sh but AGENTS.md lists it as optional")
		fi
	else
		kind="optional"
		if [[ "$OPTIONAL_LINE" != *"\`$package\`"* ]]; then
			PROBLEMS+=("$package is not in install.sh and AGENTS.md doesn't list it as optional")
		fi
	fi
	printf '%-10s %-12s %s\n' "$kind" "$package" "$(link_state "$package")"
done

for package in $DEFAULT_PACKAGES; do
	[[ -d "$package" ]] || PROBLEMS+=("install.sh links $package, which doesn't exist")
done

for dir in legacy/*/; do
	package="$(basename "$dir")"
	printf '%-10s %s\n' "legacy" "$package"
	grep -qw -- "$package" <<<"$LEGACY_LINE" || PROBLEMS+=("legacy/$package is missing from the legacy list in AGENTS.md")
done

HERDR_KEYMAP="herdr/.config/herdr-app/$(herdr_keymap)"
if [[ "$HOME/${HERDR_KEYMAP#herdr/}" -ef "$HERDR_KEYMAP" && ! "$HOME/.config/herdr-app/keys.json" -ef "$HERDR_KEYMAP" ]]; then
	PROBLEMS+=("Herdr's keys.json isn't linked to ${HERDR_KEYMAP##*/}: run scripts/link_herdr_keys.sh")
fi

function find_broken_links() {
	find "$@" -type l -lname "*${REPO_ROOT##*/}/*" ! -exec test -e {} \; -print 2>/dev/null || true
}

while IFS= read -r link; do
	[[ -n "$link" ]] && PROBLEMS+=("broken link: $link -> $(readlink "$link")")
done < <(
	find_broken_links "$HOME" -maxdepth 1
	# The top-level directories that packages, current or legacy, put files in.
	git ls-files | sed -nE 's#^(legacy/)?[^/]+/(\.[^/]+)/.*#\2#p' | sort -u | while IFS= read -r top; do
		[[ -d "$HOME/$top" ]] && find_broken_links "$HOME/$top" -mindepth 1 -maxdepth 5
	done
)

HIDDEN_FILES="$(git ls-files -v | sed -n 's/^S //p' | xargs)"
if [[ -n "$HIDDEN_FILES" ]]; then
	printf '\nEdits hidden from git: %s\n' "$HIDDEN_FILES"
fi

echo
if ((${#PROBLEMS[@]} == 0)); then
	echo "No problems found."
else
	echo "Problems:"
	printf -- '- %s\n' "${PROBLEMS[@]}"
fi
