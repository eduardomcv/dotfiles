# dotfiles

Personal configuration for the tools I use on every machine, linked into the home directory with
[GNU Stow](https://www.gnu.org/software/stow/). Editing a file here edits the live config.

If you're visiting, borrow whatever looks useful, but don't run the installer: it sets up a machine the way I like it.

## Packages

Each package is a directory laid out as it appears under `$HOME`: `neovim/.config/nvim/init.lua` is linked to
`~/.config/nvim/init.lua`.

### Default

The top-level packages, which the installer links on every machine.

| Package    | Configures                                      | Notes                                               |
| ---------- | ----------------------------------------------- | --------------------------------------------------- |
| `git`      | [Git](https://git-scm.com)                      | Diffs go through `delta`                            |
| `zsh`      | [Zsh](https://www.zsh.org)                      | Plugins managed by Antidote, which installs itself  |
| `mise`     | [mise](https://mise.jdx.dev)                    | Language runtimes and their versions                |
| `neovim`   | [Neovim](https://neovim.io)                     | Plugins use the built-in `vim.pack`                 |
| `herdr`    | Herdr                                           | Settings, keybinds and keyboard mods                |
| `agents`   | Coding agents                                   | Global directives shared by every agent             |
| `claude`   | [Claude Code](https://claude.com/claude-code)   | Needs `agents`                                      |

### Optional

Kept in `optional/`. Link them by hand on the machines that want them, and install their tool separately.

| Package    | Configures                                | Notes          |
| ---------- | ----------------------------------------- | -------------- |
| `kitty`    | [kitty](https://sw.kovidgoyal.net/kitty/) |                |
| `opencode` | [OpenCode](https://opencode.ai)           | Needs `agents` |
| `vim`      | [Vim](https://www.vim.org)                |                |

### Legacy

`legacy/` keeps retired configs for reference; they are neither installed nor maintained.

## Setup

Works on macOS and on Linux distros based on Debian, Fedora or Arch.

First [add an SSH key to GitHub](https://docs.github.com/en/authentication/connecting-to-github-with-ssh): the installer
clones the Herdr layout over SSH and stops there without one.

```sh
git clone https://github.com/eduardomcv/dotfiles.git
cd dotfiles
./scripts/install.sh
```

Run it as your normal user. It will:

1. Install the dependencies, asking for `sudo` when needed. On Linux this upgrades the system packages first. It also
   installs Homebrew if it's missing, except on Arch, which uses the AUR instead.
2. Link the default packages. If a real file is in the way, it names the file and stops without linking anything. Move
   or merge that file, then run the installer again.
3. Hide local edits to the [machine-specific files](#machine-specific-files) from git.
4. Ask for your git name and email, unless both are already set.
5. Set up [terminal-browser](#browser-for-coding-agents). On Linux this can ask for `sudo` again. If it fails, it shows why
   and the rest stays installed.

It's safe to run again. It doesn't change the login shell, so if that isn't Zsh yet:

```sh
chsh -s "$(command -v zsh)"
```

### With a coding agent

If the machine already has a coding agent, it can check for conflicts first and verify the result. Clone the repo, start
the agent inside it and paste:

```text
Set up this machine with these dotfiles. Read README.md and AGENTS.md first.

1. Run scripts/status.sh. For each package in conflict, show me how my files differ from the repo's and ask which
   version wins. Don't delete, move or overwrite anything until I answer.
2. If my global git name or email isn't set, ask me for both and set them with `git config --global`.
3. Tell me what scripts/install.sh will change on this system, then ask me to run it in my own terminal, because it can
   ask for my password. Wait until I say it's done.
4. Run scripts/status.sh again and fix any problems with the default packages. Then ask which optional packages I want
   and link those.
5. If my login shell isn't Zsh, give me the command to change it.

Don't commit or push anything.
```

## Everyday use

Run these from the root of the repo:

```sh
scripts/status.sh        # show what is linked, and any problems
stow -nvt ~ <package>    # preview linking a package
stow -t ~ <package>      # link it
stow -Dt ~ <package>     # unlink it
```

For an optional package, add `-d optional`: `stow -d optional -t ~ <package>`.

Before linking `herdr`, `agents` or `claude` by hand, create the folders their tools write to. Otherwise Stow links the
whole folder and those files end up in this repo:

```sh
mkdir -p ~/.config/herdr-app/{mods,themes,layouts} ~/.agents/skills ~/.claude/skills
```

After linking `herdr`, run `scripts/link_herdr_keys.sh` to use the keybinds for this system (macOS or Linux), and
`scripts/link_offstage.sh` to clone and link its layout, [Offstage](https://github.com/eduardomcv/herdr-offstage).

On Windows with WSL, Herdr for Windows can't use those links: run `scripts/sync_herdr_windows.sh` in WSL to copy them
into its config folder, and again after each change.

## Browser for coding agents

Agents preview and test web pages in [terminal-browser](https://terminal-browser.com), in Herdr's side panel. `⌘⇧B`
(`Ctrl+Shift+D` on Linux and Windows) or the globe button shows and hides it, and cmd-clicking a `localhost` link opens it there. Each
Herdr space has one browser, shared by its tabs and agents; each agent is told to work in a page of its own.

- **Your usual browser:** `⌘⇧E` (`Ctrl+Shift+Y`) opens the panel's page there. To send `localhost` links there too, change
  **Local links** in Herdr's Settings → Look.
- **Install:** the installer does this, as in the table below. To do it on its own, run the command for your system, then
  `scripts/setup_terminal_browser.sh`. That turns off telemetry, makes `Ctrl+W` close a browser tab (in Herdr, `⌘W` closes the
  whole Herdr tab) and, on Linux, adds what Chromium needs from the system.
- **Sign-ins:** agents share its profile with you. They're told to ask before using anything but local pages, but nothing
  enforces that, so import or sign in to as little as you can.
- **Lighthouse and performance traces:** `~/.agents/bin/browser-devtools list_pages`, then
  `~/.agents/bin/browser-devtools lighthouse_audit <pageId>`.

| Platform                             | Install                                                  | Update                                     |
| ------------------------------------ | -------------------------------------------------------- | ------------------------------------------ |
| macOS                                | `brew install --cask terminal-browser`                   | `brew upgrade --cask terminal-browser`     |
| Debian, Ubuntu, Fedora, and in WSL   | `brew install --cask terminal-browser`                   | As on macOS, then the setup script         |
| Arch and others                      | `curl -fsSL https://terminal-browser.sh/install \| bash` | `terminal-browser upgrade`                 |

On Linux, Homebrew installs only the app, so `terminal-browser setup` has to run after it. The setup script does that for you.
It installs missing system libraries (on Debian and Ubuntu), links the agent skill and, on Ubuntu, adds the AppArmor profile
that Chromium's sandbox needs. Run it again:

- **After each Homebrew update:** the app's path changes, so on Ubuntu the browser may not start until you do.
- **If its libraries go missing:** for example, when `apt autoremove` takes them after you uninstall Chrome.

On Fedora and Arch it only names the missing libraries; install those yourself.

On Windows, install it inside WSL, not on Windows itself: Herdr's WSL mode runs it there.

### Optional: an external Chrome

Agents don't need this. It helps when a test needs a signed-out profile or Chrome itself: they can also control Google Chrome
through [Chrome DevTools MCP](https://github.com/ChromeDevTools/chrome-devtools-mcp). The installer doesn't set it up.

1. Install Google Chrome and Node. In WSL, install the Linux version of Chrome inside the distro.
2. Register the server with your agent, then restart it. For Claude Code:

   ```sh
   claude mcp add --scope user chrome-devtools -- npx -y chrome-devtools-mcp@1.17.0 \
     --isolated --no-usage-statistics --no-performance-crux
   ```

   `--isolated` gives each session a temporary profile. Add `--headless` on a machine without a display. Other agents take the
   same `npx` command in their own MCP settings.

To remove it: `claude mcp remove --scope user chrome-devtools`.

## Machine-specific files

`.zshrc`, `.zshenv` and the Git and mise configs are committed as a shared baseline, and each machine can edit its own
copy. The installer hides those edits from git, so they don't show up in `git status`. This repo is public, and the Git
config holds your name and email.

To change the baseline itself:

```sh
scripts/git_skip_worktree.sh unskip
git add -p                             # stage only what every machine should get
git commit
scripts/git_skip_worktree.sh           # hide the local edits again
```

## More

- [`AGENTS.md`](AGENTS.md): maintenance rules and details, written for coding agents but useful to anyone.
- [`CONTEXT.md`](CONTEXT.md): what the terms used here mean.
- `scripts/install_logiops_config.sh`: copies the Logitech config to `/etc/logid.cfg` for
  [logiops](https://github.com/PixlOne/logiops), using `sudo`.

Licensed under the [MIT License](LICENSE).
