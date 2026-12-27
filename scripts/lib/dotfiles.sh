#!/usr/bin/env bash

DOTFILES_STOW_TARGET="$HOME"

function check_can_install_dotfiles() {
	if ! command -v stow >/dev/null 2>&1; then
		echo "Error: stow is required for managing dotfiles" >&2
		return 1
	fi

	if ! git rev-parse --show-toplevel >/dev/null 2>&1; then
		echo "Error: not inside a git repository" >&2
		return 1
	fi
}

function install_dotfiles() {
	local stow_dir
	local original_dir
	local stow_output

	if ! check_can_install_dotfiles; then
		return 1
	fi

	check_can_install_dotfiles

	# The stow directory is the same as the repository root
	stow_dir="$(git rev-parse --show-toplevel)"
	# Store the original directory where we invoked the script
	original_dir="$(pwd)"

	# Change to stow directory
	cd "$stow_dir" || return 1

	# Simulate stowing from args
	for package in "$@"; do
		if ! stow_output="$(stow -nt "$DOTFILES_STOW_TARGET" "$package" 2>&1)"; then
			echo "Error: can't link $package, so no packages were linked:" >&2
			echo "$stow_output" >&2
			return 1
		fi
	done

	# Stow packages from args
	for package in "$@"; do
		stow -t "$DOTFILES_STOW_TARGET" "$package"
	done

	# Revert to original directory
	cd "$original_dir" || return 1

	echo "Installed dotfiles for: $*"
}

function uninstall_dotfiles() {
	check_can_install_dotfiles

	# The stow directory is the same as the repository root
	stow_dir="$(git rev-parse --show-toplevel)"

	# Store the original directory where we invoked the script
	original_dir="$(pwd)"

	# Change to stow directory
	cd "$stow_dir" || return 1

	# Simulate un-stowing from args
	for package in "$@"; do
		if ! stow -nDt "$DOTFILES_STOW_TARGET" "$package" 2>/dev/null; then
			echo "Error: the stow directory $stow_dir does not contain a package named $package"
			return 1
		fi
	done

	for package in "$@"; do
		stow -Dt "$DOTFILES_STOW_TARGET" "$package"
	done

	# Revert to original directory
	cd "$original_dir" || return 1

	echo "Uninstalled dotfiles!"
}
