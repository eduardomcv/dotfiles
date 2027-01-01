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

## Browser for agents

- Agents use terminal-browser by default and the Chrome MCP server for clean-profile tests. The rules are in
  `agents/.agents/AGENTS.md`; the Herdr button, key and link handling are in Offstage (`mods/offstage-line/browser.js`).
- `scripts/setup_terminal_browser.sh` (run by `install.sh`) sets its settings, because the app rewrites that file. The app
  links its own skill into `~/.agents/skills` and `~/.claude/skills` on first run: don't add it here.
- `agents/.agents/bin/browser-devtools` runs Chrome DevTools tools in terminal-browser. It reads the version pinned in
  `chrome-devtools-mcp`, so test both after changing that. The browser's address is a secret, visible to this user's
  processes while the server runs (it stops after 10 idle minutes).

## Chrome for agents

- `agents/.agents/bin/chrome-devtools-mcp` starts the MCP server for every agent. The pinned version and the flags are set
  only there; it adds `--headless` when there's no display. After changing it, restart the agent and test it on a page.
- `scripts/setup_chrome_mcp.sh` (run by `install.sh`) installs Chrome and registers the launcher with Claude Code.
  `claude mcp add --scope user` writes to `~/.claude.json`, which also holds the account and project history, so never
  track, link or print that file.
- OpenCode's entry is in `optional/opencode/.config/opencode/opencode.json`. The first `opencode mcp list` in a folder can
  come back empty while it loads; run it again.
- Use Google Chrome, not Chromium (unsupported by the server) or Chrome for Testing (doesn't update itself). In WSL, run
  Chrome inside WSL: controlling Windows Chrome needs mirrored networking and an open debugging port.

## Moving packages

- Unlink a package before moving it (to `optional/`, `legacy/` or back); afterwards `stow -D` exits 0 but leaves broken
  links. The same goes for other machines, so remind the user to unlink there before pulling.
- If the package has files in `MACHINE_SPECIFIC_FILES`, their local edits may be private and this repo is public. Before
  moving it, save the edits outside the repo, run `git update-index --no-skip-worktree <file>` and `git restore <file>`,
  and take the file off the list.

## Repairing packages

When a package was moved in the repo before being unlinked (usually by pulling on another machine), its links still
point at the old folder. Signs in `scripts/status.sh`: a broken link into this repo, a package that should be linked
showing `not linked`, or an old top-level folder reported as missing from `install.sh`.

1. Find the old links with `readlink`; `git log --follow --name-status -- <file>` shows where the package went.
2. Check the old folder for files git didn't move, such as OpenCode's `service.json`. They keep a folder link from
   looking broken, and they may be private: the package's `.gitignore` has moved, so git may now offer to commit them.
   Don't print their contents or stage them.
3. Remove the old links. If the old package folder still exists, run `stow -Dt ~ <package>` first. It can't remove links
   to files that are no longer there, so list any that remain, ask for confirmation, then `rm` each one. Only remove
   symlinks that point into this repo's old folder, never real files.
4. Move the leftover files to the same path in the new folder with `mv -n`, then remove the empty old folders with
   `rmdir`. If a file already exists there, show the difference (unless it's private) and ask which one wins.
5. Preview with `stow -nvt ~ <package>`, then link (add `-d optional` for optional packages). Don't relink a package that
   moved to `legacy/`.
6. Run `scripts/status.sh` again, and `git status` to check that no leftover file shows up as untracked.

Don't use `stow --adopt` to get past a conflict: it overwrites the repo's files with the machine's.

## Herdr config

- Read `~/.config/herdr-app/AGENTS.md` (written by the app) first, then `herdr/.config/herdr-app/AGENTS.local.md`
  (this setup: reloading after repo edits, the Offstage layout, the key mods).
- Keys are per system: `keys.macos.json` and `keys.linux.json`. `scripts/link_herdr_keys.sh` (run by `install.sh`) links
  the right one as `~/.config/herdr-app/keys.json`; run it after stowing `herdr` by hand.

### Offstage layout

The Herdr layout, its `offstage-*` mods and the Catppuccin themes live in their own public repo, `eduardomcv/herdr-offstage`,
cloned beside this one (`../herdr-offstage`) and linked into `~/.config/herdr-app/`. The keyboard mods (`prefix`, `nav-*`,
etc.), keymaps and settings stay here.

- **Set up:** `scripts/link_offstage.sh` (run by `install.sh`) clones the repo if it's missing and links it. Run it after
  stowing `herdr` by hand. If a real file is in the way it links nothing: show how the file differs and ask which one wins.
- **Remote:** always SSH (`git@github.com:eduardomcv/herdr-offstage.git`), never HTTPS, which can't push without a separate
  login. The script doesn't change an existing clone: if `git -C ../herdr-offstage remote -v` shows HTTPS, fix it with
  `remote set-url origin`.
- **Change:** read `../herdr-offstage/AGENTS.md` and `RECIPE.md` first. Edits there are live once Herdr reloads: `touch -h` the
  link under `~/.config/herdr-app/`, run `herdr-app check` on each changed mod, then `herdr-app status`. If an error stays
  after the fix, switch to another layout and back.
- **Add, rename or remove a file or mod:** run the link script again after adding. It doesn't remove old links, so delete those
  by hand, and only if they are symlinks into `herdr-offstage`.
- **Keep in sync:** the layout's keys are in its `keys.json` and in `keys.macos.json` here. `mods/prefix` here uses its
  `offstage-worktree` mod and its `panel`, `panel-body`, `files` and `changes` ids.
- **Commit:** separately in each repo. Pushing `herdr-offstage` publishes to everyone at herdr.dev/layouts, so push it only when
  asked to for that repo.
- **Update another machine:** `git -C ../herdr-offstage pull`, then run the link script. The script never pulls.
- **Herdr for Windows** (shells in WSL) reads `%USERPROFILE%\.config\herdr-app` and can't follow WSL links. From WSL,
  `scripts/sync_herdr_windows.sh` copies Offstage, this repo's mods, `programs.json` and `keys.linux.json` (as `keys.json`)
  there, and adds the fonts and theme to its `settings.json` where they're missing. Run it after every change (`-n` to
  preview). It leaves files changed on Windows alone and shows the diff; `-f` overwrites them.
- Herdr may rewrite the layout file itself, for example when a new mod handles links. Check `git status` there, and don't
  commit a rewrite nobody asked for.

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
  repo with no peer review, so this overrides the global directives on protected branches and pull requests. Force pushes
  still need explicit confirmation.

## Agent skills

### Issue tracker

Issues and specs live in GitHub Issues on `eduardomcv/dotfiles` (public), via the `gh` CLI. See `docs/agents/issue-tracker.md`.

### Triage labels

The five default role labels, each named after its role. See `docs/agents/triage-labels.md`.

### Domain docs

Single-context: `CONTEXT.md` and `docs/adr/` at the repo root. See `docs/agents/domain.md`.
