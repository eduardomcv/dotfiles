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

The layout in use is `bare` (terminal first). `⌘⇧L` or `herdr-app do layout.switch` switches between it and the ones
Herdr ships.

### Bare

- `layouts/bare.json` is an original layout, not a clone. The terminal fills the window: no pane headers or
  borders. Splits get a hairline, and unfocused panes a `veil`. Keep new UI hidden until it's needed.
- `mods/bare-line` draws the 30px strip at the top of `space`: the tabs, and the buttons for Files and Changes on the
  right (`⌘E` and `⌘G`, delivered to `bare-line` as mod commands). The strip is
  always there, so tabs never resize the terminal. Tabs show only when there are several or a pane is zoomed. Drag the
  window by its empty part.
- A tab's first slot holds its program's icon, or its own agents' status with the sidebar's compact marks, or its number
  while the prefix is open (`mods/prefix` sets the shared `prefix.open`). Slots have fixed widths so tabs don't shift.
  The list behind the overflow counts is the popup of `mods/my-tabs`.
- The sidebar is the only global view of agents: don't show other spaces' agents elsewhere. The one exception is the dot on
  its button while it is hidden: an agent outside the shown tab is blocked. It names no agent, only the tooltip counts.
- `panel` is a full-height column beside `space`, like the sidebar, though its content follows the focused pane. It has
  two views, Changes and Files. `panel`, `panel-body`, `files` and `changes` keep the ids the prefix's `f` / `g` and
  `⌘⌥B` use.
- `panel-top` is the header of both views, drawn by `mods/bare-line` in its own block so the window can be dragged by it.
  `mods/my-changes` shares its counts as `changes.summary`, and `mods/my-files` the name of its root as `files.root`.
  While the panel is open, the two buttons are there instead of in the strip, in the same place: the lit one closes
  the panel, the other switches view.
- The dot on the Changes button means the focused pane's repo has uncommitted changes. `mods/bare-line` checks with its own
  `git status` (every 3s while the window is active) and shares it as `changes.dirty`, because `my-changes` doesn't run
  until the panel is first opened. The dot is hidden while Changes is open.
- The views open files in each other through shared `files.open` (`{on, file, line?}`) and `changes.open` (`{on, file}`),
  with absolute paths. The receiving view clears the request once it has read it.
- `sidebar` is global and tabs belong to a space, so it is a full-height column beside `space`, never under the tabs. Its
  `sidebar-top` holds the macOS window buttons and the toggle; while it is hidden, the strip makes room for both. It
  starts hidden (`⌘B`) and holds the `spaces`, `agents` and `foot` parts of `mods/my-sidebar`. Its `min` is 200
  because that mod has no narrow version.

### Mods and themes

The cloned mods below are never updated by Herdr; after an upgrade, diff each against the shipped mod it came from.

- `mods/badge` is an original mod that draws nothing; it only keeps the Dock badge at the number of blocked agents.
  It needs a block in the layout to run, which is why it sits in `top`.
- `mods/my-changes` is a clone of the shipped `changes`. It puts the file list beside the diff (stacked below 560px) and
  colors diffs with `bat`, using its built-in Catppuccin themes rather than Herdr's. Without `bat`, diffs stay plain.
- `mods/my-files` is a clone of the shipped `files`, mostly rewritten: the tree starts at the repo root, sits beside the
  preview, and the preview draws rows colored by `bat` like the diffs. The row and `bat` code is copied from
  `my-changes` (mods can't share code), so keep the two in sync. It is read-only on purpose:
  Edit opens the file in `nvim` in a new tab. The filter searches what git doesn't ignore, or only the open folders
  outside a repo. `⌘`-click on a row selects the file or folder in Finder (macOS, local files only).
  Its `link.js` opens `⌘`-clicked paths of local text files in Files, only in `bare` (the layout's `link_handlers`).
  Herdr doesn't see bare filenames as links, so only paths with a folder in them (`scripts/status.sh:40`) reach it.
- `mods/my-sidebar` is a clone of the shipped `sheet-side`. Only the `spaces`, `agents` and `foot` parts and their
  menus are left; the top row and collapsed rail were removed. The footer (`foot`) has the
  machine switcher and the Settings button. A space's menu opens on right-click or from the kebab on its row, which shows
  on the active and hovered rows. `bare-line` opens the same menu from the space's name while the sidebar is hidden.
- `mods/my-worktree` is a clone of the shipped `worktree` dialog that adds buttons to create, remove and cancel with the
  mouse. Without props it makes a new worktree for the active space, which is how `⌘⇧N` and the palette open it. The
  layouts Herdr ships still open the original from their menus.
- `mods/my-tabs` is a clone of the shipped `sheet-tabs`. Only the popup listing hidden tabs is left;
  `bare-line` opens it.
- `mods/my-toast` is a clone of the shipped `toast` that shows notifications at the top right, only in `bare` (the layout's
  `toast`). Herdr fixes its own at the bottom right, so each one hands its content to a single window and closes. That
  window does the stacking and the timeouts (8s for errors, 5s for the rest, close to Herdr's).
- Look lives in `settings.json` and the Catppuccin themes (`themes/catppuccin-{mocha,latte}.json`), with agent
  status colors (`working`, `blocked`, `done`) set in each theme's `colors`.

## Keys

`keys.json` has no key sequences or conditions, so these are original mods:

- `ctrl+a` opens `mods/prefix`, a tmux-style prefix popup. Its `⇧r` opens `mods/resize`, which resizes on hjkl/arrows
  until another key. Resize steps live in `mods/resize`.
  Key hints show after half a second. `w` / `⇧w` open the new / open worktree dialogs of `mods/my-worktree`.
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
- Don't bind `alt+` keys that type a character on macOS: keybinds ignore `option_as_alt`, so the right Option would trigger
  them too. The prefix's `alt+number` (go to space) is safe, and needed because macOS takes `ctrl+number` for desktops.
- The macOS keys are the ones named in this file. On Linux, use the action's key in `keys.linux.json` or the prefix.

## Updates

Herdr is installed as a Homebrew cask, so `settings.json` has `"updates": "off"`; update with `brew upgrade`.
