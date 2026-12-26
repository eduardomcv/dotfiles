#!/usr/bin/env bash
# Hides local edits to the machine-specific files listed in $MACHINE_SPECIFIC_FILES from git.

set -euo pipefail

# All scripts and sources are located in reference to the root of this repo.
REPO_ROOT="$(git rev-parse --show-toplevel)"

# Skip by default
UPDATE_INDEX_ARG="--skip-worktree"

MACHINE_SPECIFIC_FILES=(
	"zsh/.zshrc"
	"zsh/.zshenv"
	"git/.config/git/config"
	"mise/.config/mise/config.toml"
)

if [[ "$#" -gt 0 ]]; then
	if [[ "$1" == "unskip" || "$1" == "noskip" ]]; then
		# Undo skipping if any of the above is passed
		UPDATE_INDEX_ARG="--no-skip-worktree"
	fi
fi

for FILE in "${MACHINE_SPECIFIC_FILES[@]}"; do
	git update-index "$UPDATE_INDEX_ARG" "$REPO_ROOT/$FILE"
done
