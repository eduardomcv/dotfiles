#!/usr/bin/env bash
# Points Herdr's keys.json at the keymap for this system. Herdr reads a single file and has no per-system sections.

set -euo pipefail

REPO_ROOT="$(git rev-parse --show-toplevel)"
source "$REPO_ROOT/scripts/lib/os.sh"

HERDR_DIR="$HOME/.config/herdr-app"
KEYS="$HERDR_DIR/keys.json"
KEYMAP="$(herdr_keymap)"

if [[ ! -e "$HERDR_DIR/$KEYMAP" ]]; then
	echo "Error: $HERDR_DIR/$KEYMAP doesn't exist. Link the herdr package first." >&2
	exit 1
fi

if [[ -e "$KEYS" && ! -L "$KEYS" ]]; then
	echo "Error: $KEYS is a real file. Move or merge it into $KEYMAP, then run this again." >&2
	exit 1
fi

ln -sfn "$KEYMAP" "$KEYS"
echo "Linked Herdr's keys.json to $KEYMAP"
