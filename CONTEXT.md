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

### Machines

**Live config**:
The file a tool actually reads under the home directory. For a linked package, it is always a link into this repo.
_Avoid_: Installed config, deployed config

**Machine-specific file**:
A tracked file whose committed version is a shared baseline and whose local edits stay on that machine.
_Avoid_: Skipped file, local file, ignored file

### Herdr

**Clone**:
A personal copy of a layout or mod that Herdr ships, which Herdr upgrades never touch.
_Avoid_: Fork, override, custom mod

**Original mod**:
A mod written here from scratch, with no shipped counterpart.
_Avoid_: Custom mod, personal mod
