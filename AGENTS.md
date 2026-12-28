# AGENTS.md

This file provides guidance to AI coding agents when working with code in this repository.

## What this is

Personal dotfiles managed with GNU Stow. Each top-level directory (except `scripts/`, `config/`, `docs/`, `optional/`,
`legacy/`) is a default package, and each directory in `optional/` is an optional one. Their contents mirror `$HOME`:
`neovim/.config/nvim/...` → `~/.config/nvim/...`. Files are symlinked, so editing a file here edits the live config.

## Commands

- Full install (dependencies + stow + hiding machine-specific files + git identity prompt if unset):
  `./scripts/install.sh` — run inside the repo, as non-root.
- Stow one package manually: `stow -t ~ <package>` (dry run: `stow -nt ~ <package>`; remove: `stow -Dt ~ <package>`).
  For an optional package add `-d optional`: `stow -d optional -t ~ <package>`.
  Before stowing `herdr`, `agents` or `claude` by hand, run `mkdir -p ~/.config/herdr-app/{mods,themes,layouts}` or
  `mkdir -p ~/.agents/skills ~/.claude/skills` (`install.sh` does this). Otherwise stow links the whole folder and
  everything the app writes lands in this repo.
- If a real file is in the way of a package, `stow` reports a conflict and links nothing. Show how the file differs from
  the repo's and ask which one wins. Don't leave a backup file behind.
- Check packages: `scripts/status.sh` (read-only) lists each package's kind and link state, hidden files, broken links
  and mismatches with `install.sh`. Run it before and after changing packages.
- Hide local edits to machine-specific files from git: `scripts/git_skip_worktree.sh` (undo: `... unskip`).
  Files covered are listed in `MACHINE_SPECIFIC_FILES` there (zshrc/zshenv, git config, mise config).
  Changes to those files won't show in `git status` until unskipped.
- Logitech config (system-wide, sudo): `scripts/install_logiops_config.sh` copies `config/logid.cfg` to `/etc/logid.cfg`.
- No test suite or build.

## Layout

- Default packages are the ones in the `install_dotfiles` list in `scripts/install.sh`; add a new package there to have
  it installed.
- `optional/` holds optional packages: maintained, but stowed by hand, and `install.sh` doesn't install the tools they
  configure.
- `legacy/` holds legacy configs. Not installed; don't update them unless asked.

## Global agent config

- `agents/.agents/AGENTS.md` holds the global directives every agent shares; it is not a guide for this repo. Claude Code
  imports it from `claude/.claude/CLAUDE.md`, which adds only what is specific to Claude. OpenCode reads it through the
  symlink `optional/opencode/.config/opencode/AGENTS.md`. `claude` and `opencode` therefore need `agents` linked.
- Only custom skills that work in any agent belong here, in `agents/.agents/skills/<name>/`. OpenCode finds them in
  `~/.agents/skills`. Claude Code doesn't look there, so also add a relative symlink:
  `ln -s ../../../agents/.agents/skills/<name> claude/.claude/skills/<name>`. Then restow both packages.
- Don't store or share third-party skills and plugins (such as those from Claude's marketplace); each agent installs its
  own.
- Permission formats differ per agent, so keep the `git push` prompts in `claude/.claude/settings.json` and
  `optional/opencode/.config/opencode/opencode.json` in sync.

## Moving packages

- Unlink a package before moving it (to `optional/`, `legacy/` or back); afterwards `stow -D` exits 0 but leaves broken
  links. The same goes for other machines, so remind the user to unlink there before pulling.
- If the package has files in `MACHINE_SPECIFIC_FILES`, their local edits may be private and this repo is public. Before
  moving it, save the edits outside the repo, run `git update-index --no-skip-worktree <file>` and `git restore <file>`,
  and take the file off the list.

## Herdr config

- Read `~/.config/herdr-app/AGENTS.md` (written by the app) first, then `herdr/.config/herdr-app/AGENTS.local.md`
  (this setup: reloading after repo edits, the `bare` layout, the key mods).
- Keys are per system: `keys.macos.json` and `keys.linux.json`. `scripts/link_herdr_keys.sh` (run by `install.sh`) links
  the right one as `~/.config/herdr-app/keys.json`; run it after stowing `herdr` by hand.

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
