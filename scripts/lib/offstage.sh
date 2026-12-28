#!/usr/bin/env bash

OFFSTAGE_REPO="https://github.com/eduardomcv/herdr-offstage"
OFFSTAGE_DIR="$(dirname "$(git rev-parse --show-toplevel)")/herdr-offstage"
OFFSTAGE_TARGET="$HOME/.config/herdr-app"

# The layout comes last: Herdr rejects it while its themes or mods are missing.
# Prints each file or mod folder Herdr needs that isn't the one in the clone, relative to the clone.
function offstage_unlinked() {
	local item
	for item in "$OFFSTAGE_DIR"/{themes,mods,layouts}/*; do
		item="${item#"$OFFSTAGE_DIR"/}"
		[[ "$OFFSTAGE_TARGET/$item" -ef "$OFFSTAGE_DIR/$item" ]] && continue
		# The same file from elsewhere works just as well.
		cmp -s "$OFFSTAGE_TARGET/$item" "$OFFSTAGE_DIR/$item" && continue
		echo "$item"
	done
}
