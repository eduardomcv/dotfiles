#!/usr/bin/env bash
# Generic install script. Attempts to find the available package manager,
# install dependencies, and stow the default packages to the user's home directory.
# This script should be called inside the dotfiles git repository,
# since all scripts are sourced relative to the dotfiles's root directory.

set -euo pipefail

DOTFILES_DIR="$(git rev-parse --show-toplevel)"

source "$DOTFILES_DIR/scripts/lib/os.sh"
require_non_root

create_user_bin

source "$DOTFILES_DIR/scripts/lib/dependencies.sh"
install_dependencies

source "$DOTFILES_DIR/scripts/lib/dotfiles.sh"
# Pre-create so stow links files individually instead of folding the whole dir
# into a symlink (which would let runtime state land in this repo).
mkdir -p "$HOME/.agents/skills" "$HOME/.claude/skills" "$HOME/.config/herdr-app/mods" "$HOME/.config/herdr-app/themes" "$HOME/.config/herdr-app/layouts"

install_dotfiles \
	git \
	zsh \
	mise \
	neovim \
	herdr \
	agents \
	claude

"$DOTFILES_DIR/scripts/link_herdr_keys.sh"
"$DOTFILES_DIR/scripts/link_offstage.sh"

# Before the identity prompt: git writes the answers through the link into a tracked file.
"$DOTFILES_DIR/scripts/git_skip_worktree.sh"

source "$DOTFILES_DIR/scripts/lib/git.sh"
set_user_git_info

"$DOTFILES_DIR/scripts/setup_terminal_browser.sh"

"$DOTFILES_DIR/scripts/setup_chrome_mcp.sh" ||
	echo "Chrome control for agents isn't set up (see the error above). Everything else is installed." >&2
