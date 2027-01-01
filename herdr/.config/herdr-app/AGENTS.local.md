# Local Herdr setup

This setup is stowed from a dotfiles repo (`~/Projects/dotfiles/herdr/.config/herdr-app/`). Everything here that is
a symlink lives in that repo or, for the layout, in `~/Projects/herdr-offstage`. Edit it there, and leave the app-written
files (`view.json`, `shared.json`, `.d.ts`, `jsconfig.json`, `layouts/.state/`) out of both.

## Reloading

Herdr doesn't notice edits made through the repo path. After editing a linked file in either repo, `touch -h` its path under
`~/.config/herdr-app/` (e.g. `touch -h ~/.config/herdr-app/{keys,settings}.json`), then look for `*.error` files and run
`herdr-app status`. Mods still need `herdr-app check`.

The app writes `settings.json` itself (zoom, Settings window, layout options), so those changes show up in the
repo's `git status`.

## Layout

The layout in use is Offstage (terminal first). It has its own public repo, `eduardomcv/herdr-offstage`, cloned beside the
dotfiles (`~/Projects/herdr-offstage`) and linked from there by the dotfiles' `scripts/link_offstage.sh`. Change the layout,
the `offstage-*` mods and the Catppuccin themes there, after reading its `AGENTS.md` and `RECIPE.md`. A new mod or theme
needs the script run again. `⌘⇧L` or `herdr-app do layout.switch` switches between it and the ones Herdr ships.

What ties it to this setup:

- `⌘B`, `⌘E`, `⌘G`, `⌘⇧B`, `⌘⇧E`, `⌘⌥B` and `⌘⇧N` in `keys.macos.json` match the `keys.json` of that repo, and the
  Offstage keys in `keys.linux.json` match its `keys.linux.json`. On Linux and Windows, while Offstage is shown,
  `ctrl+shift+E` / `ctrl+shift+G` / `ctrl+shift+D` open Files, Changes and the browser,
  `ctrl+shift+Y` opens the browser's page in the system's browser, and `ctrl+shift+S` splits down,
  because `ctrl+shift+E` is Herdr's default for that.
- `mods/prefix` uses its ids `panel`, `panel-body`, `files` and `changes`, opens `offstage-worktree`, runs
  `offstage-strip.browser` and `offstage-strip.system-browser`, and sets the shared `prefix.open`, which makes the tabs show their numbers.
- Fonts live in `settings.json`. Its `theme` covers the other layouts; Offstage names the same Catppuccin themes itself.

## Keys

`keys.json` has no key sequences or conditions, so these are original mods:

- `ctrl+a` opens `mods/prefix`, a tmux-style prefix popup. Its `⇧r` opens `mods/resize`, which resizes on hjkl/arrows
  until another key. Resize steps live in `mods/resize`.
  Key hints show after half a second. `w` / `⇧w` open the new / open worktree dialogs of `offstage-worktree`.
- The prefix's `[` opens `mods/copy-mode`: vi motions over the scrollback, `v` / `V` to select, `y` to copy. A one-cell
  selection stands in for the cursor. `/` hands over to Herdr's find bar.
- `ctrl+hjkl` open `mods/nav-{left,down,up,right}`, one copy per direction (mods can't share code; keep the four in
  sync). They move between panes, and send the key to the program instead when the tab has one pane or the
  program is in `PASSTHROUGH`. A program needs its own `programs.json` entry to be matched there: unlisted
  programs all report the key `program` (that's why `fzf` is in `programs.json`).
- `⌘←` / `⌘→` go to the terminal as start / end of line (`ctrl+a` / `ctrl+e` sent as text, so they skip the prefix).
  Tabs move with `⌘⇧[` / `⌘⇧]`, `ctrl+tab`, or the prefix's `n` / `p`.

- `keys.json` is a link to `keys.macos.json` or `keys.linux.json`, made by the repo's `scripts/link_herdr_keys.sh`. Each
  file is that system's Herdr defaults plus our own keys. Herdr doesn't merge defaults, so a key missing from the file does
  nothing. Put changes to our own keys (the prefix, `ctrl+hjkl`) in both, and copy in new defaults after an upgrade
  (`defaults/keys.macos.json` and `defaults/keys.json` in `herdrdev/herdr-app`).
- Don't bind `ctrl+alt+` keys on Linux and Windows: on Windows that is AltGr, which types `€`, `{` and others.
- Don't bind `alt+` keys that type a character on macOS: keybinds ignore `option_as_alt`, so the right Option would trigger
  them too. Spaces use `⌘⌥number` because macOS takes `ctrl+number` for desktops; the prefix's `alt+number` is also safe.
- The macOS keys are the ones named in this file. On Linux, use the action's key in `keys.linux.json` or the prefix.

## Updates

Herdr is installed as a Homebrew cask, so `settings.json` has `"updates": "off"`; update with `brew upgrade`.
After an upgrade, copy new default keys into both keymaps (see Keys) and diff Offstage's cloned mods against the shipped
ones (see "Cloned mods" in its `AGENTS.md`).
