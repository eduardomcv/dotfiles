# Dotfiles

Personal configuration for the tools used on every machine, kept in one repo and linked into the home directory.

## Language

### Packages

**Package**:
A directory holding one tool's configuration, laid out as it appears under the home directory.
_Avoid_: Config, module, stow directory

**Default package**:
A package that every install links, kept at the top level of the repo.
_Avoid_: Core package, installed package

**Optional package**:
A maintained package that is linked by hand on the machines that want it, kept in `optional/`.
_Avoid_: Extra, unused package

**Legacy config**:
Retired configuration kept for reference in `legacy/`, neither installed nor maintained.
_Avoid_: Old package, archived package, deprecated config

**Dependency**:
Software that a system package manager installs so the packages have something to configure.
_Avoid_: Package

**Global directives**:
The instructions every coding agent follows in any project, as opposed to the guide for working in this repo.
_Avoid_: Global rules, agent config

### Linking

**Link**:
To make a package's files appear in the home directory as symlinks into this repo.
_Avoid_: Install, deploy

**Conflict**:
A real file in the home directory sitting where a package's link should go. The owner decides which version wins.
_Avoid_: Mismatch, merge conflict

**Leftover file**:
An untracked file that stays in a package's old folder after git moves the package. It may be private.
_Avoid_: Orphan, stray file

**Repair**:
To relink a package whose links still point at the folder it was moved from, keeping its leftover files.
_Avoid_: Reinstall, restow, fix

### Machines

**Live config**:
The file a tool actually reads under the home directory. For a linked package, it is always a link into this repo.
_Avoid_: Installed config, deployed config

**Machine-specific file**:
A tracked file whose committed version is a shared baseline and whose local edits stay on that machine.
_Avoid_: Skipped file, local file, ignored file

### Herdr

**Offstage**:
The Herdr layout used here, together with the mods and themes it needs. It is published from its own repo and linked from
there, so it is not a package.
_Avoid_: Bare layout, herdr package

**Clone**:
A personal copy of a layout or mod that Herdr ships, which Herdr upgrades never touch.
_Avoid_: Fork, override, custom mod

**Original**:
A layout or mod written from scratch, here or in Offstage, with no shipped counterpart.
_Avoid_: Custom mod, personal mod

**Keymap**:
The complete set of Herdr keys for one operating system: Herdr's defaults plus the personal ones.
_Avoid_: Shortcuts file
