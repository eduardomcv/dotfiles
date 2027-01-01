#!/usr/bin/env bash
# Reports the kind and link state of every package, plus hidden files, broken links and install.sh mismatches. Read-only.

set -euo pipefail

REPO_ROOT="$(git rev-parse --show-toplevel)"
cd "$REPO_ROOT"

source scripts/lib/os.sh
source scripts/lib/offstage.sh
source scripts/lib/chrome.sh

PROBLEMS=()

DEFAULT_PACKAGES="$(awk '
	/^install_dotfiles/ { inside = 1; sub(/^install_dotfiles/, "") }
	inside { more = /\\$/; gsub(/\\/, ""); print; if (!more) exit }
' scripts/install.sh | xargs)"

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

function report() {
	printf '%-10s %-12s %s\n' "$1" "$2" "$3"
}

for dir in */; do
	package="${dir%/}"
	case "$package" in
	scripts | config | docs | optional | legacy) continue ;;
	esac

	report "default" "$package" "$(link_state "$package")"
	if [[ " $DEFAULT_PACKAGES " != *" $package "* ]]; then
		PROBLEMS+=("$package is a top-level package but install.sh doesn't link it: add it there or move it to optional/")
	fi
done

for package in $DEFAULT_PACKAGES; do
	[[ -d "$package" ]] || PROBLEMS+=("install.sh links $package, which doesn't exist")
done

for dir in optional/*/; do
	report "optional" "$(basename "$dir")" "$(link_state "${dir%/}")"
done

for dir in legacy/*/; do
	report "legacy" "$(basename "$dir")" "-"
done

HERDR_KEYMAP="herdr/.config/herdr-app/$(herdr_keymap)"
if [[ "$HOME/${HERDR_KEYMAP#herdr/}" -ef "$HERDR_KEYMAP" && ! "$HOME/.config/herdr-app/keys.json" -ef "$HERDR_KEYMAP" ]]; then
	PROBLEMS+=("Herdr's keys.json isn't linked to ${HERDR_KEYMAP##*/}: run scripts/link_herdr_keys.sh")
fi

if [[ "$HOME/${HERDR_KEYMAP#herdr/}" -ef "$HERDR_KEYMAP" ]] && { [[ ! -d "$OFFSTAGE_DIR" ]] || [[ -n "$(offstage_unlinked)" ]]; }; then
	PROBLEMS+=("Herdr's Offstage layout isn't fully linked: run scripts/link_offstage.sh")
fi

# Only macOS: elsewhere it's installed by hand. Running it would start its own first-time setup, so don't.
if [[ "$(uname -s)" == "Darwin" ]] && ! command -v terminal-browser >/dev/null 2>&1; then
	PROBLEMS+=("terminal-browser isn't installed: run 'brew install --cask terminal-browser', then scripts/setup_terminal_browser.sh")
fi

if ! chrome_installed; then
	PROBLEMS+=("Google Chrome isn't installed, so agents can't control it: run scripts/setup_chrome_mcp.sh")
fi

if ! chrome_mcp_registered; then
	PROBLEMS+=("Claude Code's $CHROME_MCP_NAME MCP server is missing or outdated: run scripts/setup_chrome_mcp.sh")
fi

function find_broken_links() {
	find "$@" -type l -lname "*${REPO_ROOT##*/}/*" ! -exec test -e {} \; -print 2>/dev/null || true
}

while IFS= read -r link; do
	[[ -n "$link" ]] && PROBLEMS+=("broken link: $link -> $(readlink "$link")")
done < <(
	find_broken_links "$HOME" -maxdepth 1
	# The top-level directories that packages of any kind put files in.
	git ls-files | sed -nE 's#^((optional|legacy)/)?[^/]+/(\.[^/]+)/.*#\3#p' | sort -u | while IFS= read -r top; do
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
