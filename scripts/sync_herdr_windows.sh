#!/usr/bin/env bash
# Copies the Herdr config into the config folder of Herdr for Windows, run from WSL. That app reads its own folder on
# Windows and can't follow links made in WSL, so the files are copied: run this again after changing them.
#
# Copies Offstage (themes, mods, layout), this repo's mods and programs.json, and keys.linux.json as keys.json (Windows
# and Linux share Herdr's default keys). Adds the fonts and theme of this repo's settings.json where Windows has none.
# A file changed on the Windows side since the last sync is shown as a diff and left alone, unless -f is given.
# Files removed from the repos are removed from Windows, if they weren't changed there.
#
# Usage: sync_herdr_windows.sh [-n] [-f]
#   -n  show what would change, change nothing
#   -f  overwrite files changed on the Windows side
# HERDR_WINDOWS_HOME overrides the target folder (a WSL path).

set -euo pipefail

REPO_ROOT="$(git rev-parse --show-toplevel)"
source "$REPO_ROOT/scripts/lib/offstage.sh"

HERDR_REPO_DIR="$REPO_ROOT/herdr/.config/herdr-app"
STATE_FILE="${XDG_STATE_HOME:-$HOME/.local/state}/herdr-windows-sync/manifest"
# Settings added only where the Windows file has none, so choices made in the app stay.
SETTINGS_KEYS=(font font_size font_weight ui_font theme telemetry)

DRY_RUN=0
FORCE=0

function usage() {
	sed -n 's/^# \{0,1\}//; /^Usage:/,/^HERDR_WINDOWS_HOME/p' "$0"
}

while getopts "nfh" opt; do
	case "$opt" in
	n) DRY_RUN=1 ;;
	f) FORCE=1 ;;
	h)
		usage
		exit 0
		;;
	*)
		usage >&2
		exit 2
		;;
	esac
done

if ! grep -qi microsoft /proc/version 2>/dev/null; then
	echo "Error: run this inside WSL." >&2
	exit 1
fi

if [[ ! -d "$OFFSTAGE_DIR" ]]; then
	echo "Error: $OFFSTAGE_DIR doesn't exist. Run scripts/link_offstage.sh first." >&2
	exit 1
fi

function windows_app_home() {
	local profile

	if [[ -n "${HERDR_WINDOWS_HOME:-}" ]]; then
		echo "$HERDR_WINDOWS_HOME"
		return 0
	fi

	# cmd.exe complains when started from a WSL folder.
	profile="$(cd /mnt/c && cmd.exe /c 'echo %USERPROFILE%' 2>/dev/null | tr -d '\r')"
	if [[ -z "$profile" || "$profile" == "%USERPROFILE%" ]]; then
		echo "Error: couldn't find the Windows user folder. Set HERDR_WINDOWS_HOME." >&2
		return 1
	fi

	echo "$(wslpath -u "$profile")/.config/herdr-app"
}

# Prints "<source>\t<path in the app folder>" for every file to copy. Themes and mods come before the layout,
# because Herdr rejects a layout while its themes or mods are missing.
function sources() {
	local file

	git -C "$OFFSTAGE_DIR" ls-files --cached --others --exclude-standard -- themes mods |
		while IFS= read -r file; do
			printf '%s\t%s\n' "$OFFSTAGE_DIR/$file" "$file"
		done

	git -C "$REPO_ROOT" ls-files --cached --others --exclude-standard -- "${HERDR_REPO_DIR#"$REPO_ROOT"/}/mods" |
		while IFS= read -r file; do
			printf '%s\t%s\n' "$REPO_ROOT/$file" "${file#"${HERDR_REPO_DIR#"$REPO_ROOT"/}"/}"
		done

	printf '%s\t%s\n' "$HERDR_REPO_DIR/programs.json" "programs.json"
	printf '%s\t%s\n' "$HERDR_REPO_DIR/keys.linux.json" "keys.json"

	git -C "$OFFSTAGE_DIR" ls-files --cached --others --exclude-standard -- layouts |
		while IFS= read -r file; do
			printf '%s\t%s\n' "$OFFSTAGE_DIR/$file" "$file"
		done
}

function file_hash() {
	sha256sum "$1" | cut -d' ' -f1
}

APP_HOME="$(windows_app_home)"
if [[ ! -d "$APP_HOME" ]]; then
	echo "Error: $APP_HOME doesn't exist. Start Herdr for Windows once first." >&2
	exit 1
fi

declare -A SYNCED=()
if [[ -f "$STATE_FILE" ]]; then
	while IFS=$'\t' read -r hash path; do
		[[ -n "$path" ]] && SYNCED["$path"]="$hash"
	done <"$STATE_FILE"
fi

declare -A MANIFEST=()
COPIED=0
CONFLICTS=()

while IFS=$'\t' read -r src rel; do
	[[ "${rel##*/}" == ".gitignore" ]] && continue
	dest="$APP_HOME/$rel"
	src_hash="$(file_hash "$src")"

	if [[ -e "$dest" ]]; then
		dest_hash="$(file_hash "$dest")"
		if [[ "$dest_hash" == "$src_hash" ]]; then
			MANIFEST["$rel"]="$src_hash"
			continue
		fi
		if [[ "$dest_hash" != "${SYNCED[$rel]:-}" ]] && ((!FORCE)); then
			echo "Changed on Windows, left alone: $rel"
			diff -u --label "windows/$rel" --label "repo/$rel" "$dest" "$src" || true
			CONFLICTS+=("$rel")
			# Keep the old record, so the file stays a conflict until it's resolved.
			[[ -n "${SYNCED[$rel]:-}" ]] && MANIFEST["$rel"]="${SYNCED[$rel]}"
			continue
		fi
	fi

	echo "Copy $rel"
	if ((!DRY_RUN)); then
		mkdir -p "$(dirname "$dest")"
		cp "$src" "$dest"
	fi
	MANIFEST["$rel"]="$src_hash"
	COPIED=$((COPIED + 1))
done < <(sources)

for rel in "${!SYNCED[@]}"; do
	[[ -n "${MANIFEST[$rel]:-}" ]] && continue
	dest="$APP_HOME/$rel"
	[[ -e "$dest" ]] || continue
	if [[ "$(file_hash "$dest")" == "${SYNCED[$rel]}" ]]; then
		echo "Remove $rel"
		if ((!DRY_RUN)); then
			rm "$dest"
			# Drop folders left empty, such as a removed mod's.
			rmdir -p --ignore-fail-on-non-empty "$(dirname "$dest")" 2>/dev/null || true
		fi
	else
		echo "No longer in the repos but changed on Windows, left alone: $rel"
	fi
done

python3 - "$HERDR_REPO_DIR/settings.json" "$APP_HOME/settings.json" "$DRY_RUN" "${SETTINGS_KEYS[@]}" <<'EOF'
import json, sys

repo_path, windows_path, dry_run, keys = sys.argv[1], sys.argv[2], sys.argv[3] == "1", sys.argv[4:]
with open(repo_path) as f:
    repo = json.load(f)
try:
    with open(windows_path) as f:
        windows = json.load(f)
except FileNotFoundError:
    windows = {}

added = [k for k in keys if k in repo and k not in windows]
for k in added:
    windows[k] = repo[k]
    print(f"Add settings.json {k}: {json.dumps(repo[k])}")

if added and not dry_run:
    with open(windows_path, "w") as f:
        json.dump(windows, f, indent=2)
        f.write("\n")
EOF

if ((!DRY_RUN)); then
	mkdir -p "$(dirname "$STATE_FILE")"
	for rel in "${!MANIFEST[@]}"; do
		printf '%s\t%s\n' "${MANIFEST[$rel]}" "$rel"
	done | sort -k2 >"$STATE_FILE"
fi

echo
if ((DRY_RUN)); then
	echo "Dry run: $COPIED files would be copied to $APP_HOME"
else
	echo "Copied $COPIED files to $APP_HOME"
fi

if ((${#CONFLICTS[@]} > 0)); then
	echo "Changed on Windows since the last sync, so not copied: ${CONFLICTS[*]}"
	echo "Bring those changes into the repos, or run again with -f to overwrite them."
	exit 1
fi
