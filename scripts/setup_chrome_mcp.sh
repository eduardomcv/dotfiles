#!/usr/bin/env bash
# Installs Google Chrome if it's missing and registers the Chrome DevTools MCP server with Claude Code.
# Safe to run again.

set -euo pipefail

REPO_ROOT="$(git rev-parse --show-toplevel)"
source "$REPO_ROOT/scripts/lib/os.sh"
source "$REPO_ROOT/scripts/lib/dependencies.sh"
source "$REPO_ROOT/scripts/lib/chrome.sh"

function install_chrome_apt() {
	local arch="$1" download_dir

	download_dir="$(mktemp -d)"
	# Lets apt's sandbox user read the download.
	chmod 755 "$download_dir"
	curl -fL -o "$download_dir/chrome.deb" "https://dl.google.com/linux/direct/google-chrome-stable_current_$arch.deb"
	sudo apt install -y "$download_dir/chrome.deb"
	rm -rf "$download_dir"
}

function install_chrome_dnf() {
	sudo rpm --import https://dl.google.com/linux/linux_signing_key.pub
	sudo dnf install -y --setopt=localpkg_gpgcheck=1 \
		"https://dl.google.com/linux/direct/google-chrome-stable_current_$1.rpm"
}

function install_chrome() {
	local os_base deb_arch rpm_arch

	os_base="$(get_os_base)"

	if [[ "$os_base" == "macos" ]]; then
		# --adopt takes over a copy that was installed by hand.
		brew install --cask --adopt google-chrome
		return
	fi

	case "$(uname -m)" in
	x86_64)
		deb_arch="amd64"
		rpm_arch="x86_64"
		;;
	aarch64 | arm64)
		deb_arch="arm64"
		rpm_arch="aarch64"
		;;
	*)
		echo "Error: Google doesn't publish Chrome for Linux on $(uname -m)." >&2
		return 1
		;;
	esac

	case "$os_base" in
	debian)
		install_chrome_apt "$deb_arch"
		;;
	fedora)
		install_chrome_dnf "$rpm_arch"
		;;
	arch)
		aur_helper_check
		# No --noconfirm, to keep the helper's review prompts.
		"$(get_aur_helper)" -S --needed google-chrome
		;;
	esac
}

function register_chrome_mcp() {
	if [[ ! -x "$CHROME_MCP_LAUNCHER" ]]; then
		echo "Error: $CHROME_MCP_LAUNCHER doesn't exist. Link the agents package first." >&2
		return 1
	fi

	if ! command -v claude >/dev/null 2>&1; then
		echo "Error: Claude Code isn't installed, so the MCP server wasn't registered." >&2
		return 1
	fi

	if chrome_mcp_registered; then
		echo "The $CHROME_MCP_NAME MCP server is already registered with Claude Code"
		return
	fi

	if [[ -n "$(chrome_mcp_entry)" ]]; then
		echo "Replacing the existing $CHROME_MCP_NAME registration"
		claude mcp remove --scope user "$CHROME_MCP_NAME"
	fi

	claude mcp add --scope user "$CHROME_MCP_NAME" -- "$CHROME_MCP_LAUNCHER"
	echo "Restart Claude Code to load it"
}

require_non_root
brew_source

if chrome_installed; then
	echo "Google Chrome is already installed"
else
	install_chrome
fi

register_chrome_mcp
