# AGENTS.md

This file provides guidance to AI coding agents when working with code in this repository.

## What this is

Personal dotfiles managed with GNU Stow. Each top-level directory (except `scripts/`, `config/`, `docs/`, `legacy/`) is a
package whose contents mirror `$HOME`: `neovim/.config/nvim/...` → `~/.config/nvim/...`. Files are symlinked,
so editing a file here edits the live config.

## Commands

- Full install (dependencies + stow + git identity prompt): `./scripts/install.sh` — run inside the repo, as non-root.
- Stow one package manually: `stow -t ~ <package>` (dry run: `stow -nt ~ <package>`; remove: `stow -Dt ~ <package>`).
  Before stowing `herdr` or `claude` by hand, run `mkdir -p ~/.config/herdr-app/{mods,themes,layouts}` or
  `mkdir -p ~/.claude` (`install.sh` does this). Otherwise stow links the whole folder and everything the app writes
  lands in this repo.
- Hide local edits to machine-specific files from git: `scripts/git_skip_worktree.sh` (undo: `... unskip`).
  Files covered are listed in `MACHINE_SPECIFIC_FILES` there (zshrc/zshenv, git config, mise config).
  Changes to those files won't show in `git status` until unskipped.
- Logitech config (system-wide, sudo): `scripts/install_logiops_config.sh` copies `config/logid.cfg` to `/etc/logid.cfg`.
- No test suite or build.

## Layout

- Default packages are the ones in the `install_dotfiles` list in `scripts/install.sh`; add a new package there to have
  it installed. `kitty`, `opencode`, `rex` and `vim` are optional packages: maintained, but stowed by hand, and
  `install.sh` doesn't install the tools they configure.
- `legacy/` holds legacy configs (agents, emacs, ghostty, hyprland/omarchy, tmux, wezterm, zed). Not installed; don't
  update them unless asked.
- `claude/.claude/CLAUDE.md` holds the global agent directives (inlined) and is stowed to `~/.claude/`; it is not a guide
  for this repo.

## Herdr config

- Read `~/.config/herdr-app/AGENTS.md` (written by the app) first, then `herdr/.config/herdr-app/AGENTS.local.md`
  (this setup: reloading after repo edits, the personal layout, the key mods).

## Neovim config

- Plugins use built-in `vim.pack` (lockfile `nvim-pack-lock.json`) wrapped by the author's own `lack.nvim`
  (`lua/core/lack.lua`), which exposes a global `use({...})` taking lazy-style specs (`dependencies`, etc.).
  Each `lua/plugins/<area>.lua` calls `use(...)` then configures the plugin directly.
- New plugin files must be `require`d in `lua/plugins/init.lua`; order there matters.
- LSP uses the `vim.lsp.config(...)` API (Neovim 0.11+) with mason-lspconfig handling installation.

## Conventions

- Shell scripts: bash, `set -euo pipefail` in entrypoints, tab indentation, repo root resolved via
  `git rev-parse --show-toplevel`.

## Git workflow

- When asked to push, push directly to `main` without a warning, extra confirmation, branch or PR. This is a personal
  repo with no peer review, so this overrides the global rules on protected branches and pull requests. Force pushes
  still need explicit confirmation.

## Agent skills

### Issue tracker

Issues and specs live in GitHub Issues on `eduardomcv/dotfiles` (public), via the `gh` CLI. See `docs/agents/issue-tracker.md`.

### Triage labels

The five default role labels, each named after its role. See `docs/agents/triage-labels.md`.

### Domain docs

Single-context: `CONTEXT.md` and `docs/adr/` at the repo root. See `docs/agents/domain.md`.
