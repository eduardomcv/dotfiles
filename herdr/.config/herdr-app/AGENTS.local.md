# Local Herdr setup

This setup is stowed from a dotfiles repo (`~/Projects/dotfiles/herdr/.config/herdr-app/`). Everything here that is
a symlink lives in that repo; edit it there, and leave the app-written files (`view.json`, `shared.json`, `.d.ts`,
`jsconfig.json`, `layouts/.state/`) out of it.

## Reloading

Herdr doesn't notice edits made through the repo path. After editing a stowed file, `touch -h` its path under
`~/.config/herdr-app/` (e.g. `touch -h ~/.config/herdr-app/{keys,settings}.json`), then look for `*.error` files and run
`herdr-app status`. Mods still need `herdr-app check`.

The app writes `settings.json` itself (zoom, Settings window, layout options), so those changes show up in the
repo's `git status`.

## Layouts

Two layouts, switched with `⌘⇧L` or `herdr-app do layout.switch`: `bare` (terminal first) and `personal` (sidebar and
panels). They share keys, themes and the prefix.

### Bare

- `layouts/bare.json` is an original layout, not a clone. The terminal fills the window: no pane headers or
  borders. Splits get a hairline, and unfocused panes a `veil`. Keep new UI hidden until it's needed.
- `mods/bare-line` draws the 30px strip at the top of `space`: the tabs, and the Changes toggle on the right (`⌘G`,
  delivered to `bare-line` as a mod command). Files has no button, only the prefix's `f`. The strip is always there, so
  tabs never resize the terminal. Tabs show only when there are several or a pane is zoomed. Drag the window by its
  empty part.
- A tab's first slot holds its program's icon, or its own agents' status with the sidebar's compact marks, or its number
  while the prefix is open (`mods/prefix` sets the shared `prefix.open`). Slots have fixed widths so tabs don't shift.
  The list behind the overflow counts is the popup of `mods/my-tabs`.
- The sidebar is the only global view of agents: don't show other spaces' agents elsewhere.
- `panel` and `panel-body` keep the ids the prefix's `f` / `g` and `⌘⌥B` use.
- `sidebar` is global and tabs belong to a space, so it is a full-height column beside `space`, never under the tabs. Its
  `sidebar-top` holds the macOS window buttons and the toggle; while it is hidden, the strip makes room for both. It
  starts hidden (`⌘B`) and holds the `spaces` and `agents` parts of `mods/my-sidebar`. Its `min` of 200 keeps it above
  the width where that mod folds to a rail.

### Personal

- `layouts/personal.json` is a clone of the shipped `main`. Herdr never updates clones, so after
  a Herdr upgrade, diff it against `layouts/main.json` to pick up changes. The edits against `main`: `title`, pane
  `veil` 0.3, the tab bar (`my-tabs`) at the bottom of `work`, with the empty `work-bottom` row moved to the top as
  `work-top` and holding a `badge` block, and `my-changes` in a wider `panel`,
  which gets a `border` and `radius` instead of `corners` in the `pane_gaps` options (Herdr ignores `corners` on a
  bordered container).
- `mods/badge` is an original mod that draws nothing; it only keeps the Dock badge at the number of blocked agents.
  It needs a block in the layout to run, which is why it sits in `work-top`.
- `mods/my-changes` is a clone of the shipped `changes` (also not updated by Herdr; diff the two after an upgrade). It puts
  the file list beside the diff (stacked below 560px) and colors diffs with `bat`, using its built-in Catppuccin
  themes rather than Herdr's. Without `bat`, diffs stay plain. The panel's `size` is 900 and `max` 1400 to fit it.
- `mods/my-sidebar` is a clone of the shipped `sheet-side`, with the same upgrade caveat. In the collapsed sidebar it
  puts the toggle under the macOS window buttons (instead of a `»` at the bottom) and pads the agents list. Its footer has
  the settings button first and an inset line on top, level with the sheet's bottom edge: keep `sidebar-footer` 1px
  taller than `tabs`.
- `mods/my-tabs` is a clone of the shipped `sheet-tabs`, with the same upgrade caveat. Its tabs hang from the sheet
  instead of standing on it, and it makes `work-top` taller when the sidebar is too narrow for the macOS window buttons.
- Look lives in `settings.json` and the Catppuccin themes (`themes/catppuccin-{mocha,latte}.json`), with agent
  status colors (`working`, `blocked`, `done`) set in each theme's `colors`.

## Keys

`keys.json` has no key sequences or conditions, so these are original mods:

- `ctrl+a` opens `mods/prefix`, a tmux-style prefix popup. Its `⇧r` opens `mods/resize`, which resizes on hjkl/arrows
  until another key. Resize steps live in `mods/resize`.
  Key hints show after half a second.
- The prefix's `[` opens `mods/copy-mode`: vi motions over the scrollback, `v` / `V` to select, `y` to copy. A one-cell
  selection stands in for the cursor. `/` hands over to Herdr's find bar.
- `ctrl+hjkl` open `mods/nav-{left,down,up,right}`, one copy per direction (mods can't share code; keep the four in
  sync). They move between panes, and send the key to the program instead when the tab has one pane or the
  program is in `PASSTHROUGH`. A program needs its own `programs.json` entry to be matched there: unlisted
  programs all report the key `program` (that's why `fzf` is in `programs.json`).
- `⌘←` / `⌘→` go to the terminal as start / end of line (`ctrl+a` / `ctrl+e` sent as text, so they skip the prefix).
  Tabs move with `⌘⇧[` / `⌘⇧]`, `ctrl+tab`, or the prefix's `n` / `p`.

## Updates

Herdr is installed as a Homebrew cask, so `settings.json` has `"updates": "off"`; update with `brew upgrade`.
