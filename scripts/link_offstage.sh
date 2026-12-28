#!/usr/bin/env bash
# Links the Offstage layout into Herdr's config, cloning its repo beside this one if it isn't there.
# It never updates an existing clone.

set -euo pipefail

source "$(git rev-parse --show-toplevel)/scripts/lib/offstage.sh"

if [[ ! -d "$OFFSTAGE_DIR" ]]; then
	git clone "$OFFSTAGE_REPO" "$OFFSTAGE_DIR"
fi

UNLINKED="$(offstage_unlinked)"

while IFS= read -r item; do
	if [[ -n "$item" && -e "$OFFSTAGE_TARGET/$item" ]]; then
		echo "Error: $OFFSTAGE_TARGET/$item is in the way, so nothing was linked." >&2
		exit 1
	fi
done <<<"$UNLINKED"

mkdir -p "$OFFSTAGE_TARGET"/{layouts,mods,themes}
while IFS= read -r item; do
	[[ -n "$item" ]] || continue
	# Only a missing or broken link gets here.
	ln -sfn "$OFFSTAGE_DIR/$item" "$OFFSTAGE_TARGET/$item"
	echo "Linked $item"
done <<<"$UNLINKED"

echo "Offstage is linked from $OFFSTAGE_DIR"
