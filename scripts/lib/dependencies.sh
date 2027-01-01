#!/usr/bin/env bash

function brew_source() {
	if [[ -x /home/linuxbrew/.linuxbrew/bin/brew ]]; then
		eval "$(/home/linuxbrew/.linuxbrew/bin/brew shellenv)"
	elif [[ -x /opt/homebrew/bin/brew ]]; then
		eval "$(/opt/homebrew/bin/brew shellenv)"
	fi
}

function brew_check() {
	# Try to source brew
	brew_source

	# Install homebrew if brew command could not be found
	if ! command -v brew >/dev/null 2>&1; then
		/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
		# Source after install
		brew_source
	fi
}

# For distros without a Herdr package: its Homebrew cask is macOS only.
function install_herdr_linux() {
	curl -fsSL https://releases.herdr.dev/app/install.sh | sh
}

# For Arch, which doesn't use Homebrew here. Its installer downloads everything again and closes open browsers, so
# it runs only once; `terminal-browser upgrade` updates it. setup_terminal_browser.sh does the setup skipped here.
function install_terminal_browser_linux() {
	if command -v terminal-browser >/dev/null 2>&1 || [[ -x "$HOME/.local/bin/terminal-browser" ]]; then
		echo "terminal-browser is already installed"
		return
	fi

	curl -fsSL https://terminal-browser.sh/install | TERMINAL_BROWSER_SKIP_SETUP=1 bash
}

function install_macos() {
	brew_check

	brew install \
		stow \
		ripgrep \
		fd \
		bat \
		git-delta \
		fzf \
		jq \
		zoxide \
		eza \
		tlrc \
		lazygit \
		mise \
		tree-sitter-cli \
		neovim

	brew install --cask \
		font-iosevka \
		herdr-app \
		terminal-browser \
		claude-code
}

function check_rpmfusion() {
	echo "Checking if RPM Fusion is enabled..."

	if ! dnf repolist | grep -q rpmfusion-nonfree; then
		sudo dnf config-manager setopt fedora-cisco-openh264.enabled=1

		sudo dnf install -y \
			"https://mirrors.rpmfusion.org/free/fedora/rpmfusion-free-release-$(rpm -E %fedora).noarch.rpm" \
			"https://mirrors.rpmfusion.org/nonfree/fedora/rpmfusion-nonfree-release-$(rpm -E %fedora).noarch.rpm"
	else
		echo "RPM Fusion is already enabled!"
	fi
}

function enable_copr() {
	local COPR_NAMES=(
		"peterwu/iosevka"
		"imput/helium"
		"jdxcode/mise"
	)

	echo "Checking if COPRs are enabled..."
	local enabled_coprs
	enabled_coprs=$(dnf copr list 2>/dev/null)

	for name in "${COPR_NAMES[@]}"; do
		if ! echo "$enabled_coprs" | grep -q "${name}"; then
			echo "Enabling COPR: $name"
			sudo dnf copr enable -y "$name"
		else
			echo "COPR already enabled: $name"
		fi
	done
}

function install_dnf() {
	# update system
	sudo dnf update -y

	check_rpmfusion
	enable_copr

	sudo dnf install -y \
		@development-tools \
		autoconf \
		make \
		bzip2 \
		openssl-devel \
		libyaml-devel \
		libffi-devel \
		readline-devel \
		gdbm-devel \
		ncurses-devel \
		perl-FindBin \
		zlib-ng-compat-devel \
		cmake \
		gcc-c++ \
		libtool \
		wl-clipboard \
		zsh \
		stow \
		fd \
		bat \
		git-delta \
		eza \
		fzf \
		jq \
		zoxide \
		mise \
		iosevka-fonts

	brew_check

	brew install \
		tlrc \
		lazygit \
		ripgrep \
		tree-sitter-cli \
		neovim

	brew install --cask \
		terminal-browser \
		claude-code

	install_herdr_linux
}

function install_apt() {
	sudo apt update && sudo apt upgrade -y

	sudo apt install -y \
		build-essential \
		software-properties-common \
		pkg-config \
		libreadline-dev \
		unzip \
		git \
		stow \
		zsh

	brew_check

	brew install \
		ripgrep \
		fd \
		bat \
		git-delta \
		fzf \
		jq \
		zoxide \
		eza \
		tlrc \
		lazygit \
		mise \
		tree-sitter-cli \
		neovim

	brew install --cask \
		font-iosevka \
		terminal-browser \
		claude-code

	install_herdr_linux
}

function get_aur_helper() {
	local helper

	for helper in yay paru; do
		if command -v "$helper" >/dev/null 2>&1; then
			echo "$helper"
			return 0
		fi
	done

	return 1
}

function aur_helper_check() {
	local build_dir

	if get_aur_helper >/dev/null; then
		return 0
	fi

	echo "No AUR helper found, installing yay..."
	build_dir="$(mktemp -d)"
	git clone --depth=1 https://aur.archlinux.org/yay-bin.git "$build_dir/yay-bin"
	(cd "$build_dir/yay-bin" && makepkg -si --noconfirm)
	rm -rf "$build_dir"
}

function install_pacman() {
	sudo pacman -Syu --noconfirm

	sudo pacman -S --noconfirm --needed \
		base-devel \
		cmake \
		libffi \
		libyaml \
		openssl \
		zip \
		unzip \
		git \
		stow \
		zsh \
		fd \
		ripgrep \
		wl-clipboard \
		fzf \
		jq \
		zoxide \
		bat \
		git-delta \
		eza \
		tldr \
		mise \
		lazygit \
		tree-sitter-cli \
		ttc-iosevka \
		neovim

	aur_helper_check

	# No --noconfirm: AUR packages are user-submitted, so keep the helper's review prompts.
	"$(get_aur_helper)" -S --needed \
		claude-code \
		herdr-app-bin \
		herdr-core-bin

	install_terminal_browser_linux
}

function install_dependencies() {
	local dotfiles_dir
	local os_base

	dotfiles_dir="$(git rev-parse --show-toplevel)"
	source "$dotfiles_dir/scripts/lib/os.sh"

	os_base="$(get_os_base)"

	case $os_base in
	arch)
		install_pacman
		;;
	debian)
		install_apt
		;;
	fedora)
		install_dnf
		;;
	macos)
		install_macos
		;;
	*)
		echo "No install script exists for $os_base" >&2
		exit 1
		;;
	esac
}
