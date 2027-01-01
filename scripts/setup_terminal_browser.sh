#!/usr/bin/env bash
# Sets terminal-browser's settings. The app writes that file itself, so it isn't linked from here.
# On Linux it first runs terminal-browser's own setup, which can ask for the password. Safe to run again.

set -euo pipefail

# Where its own installer puts it. A new machine's shell may not have this on the PATH yet.
export PATH="$PATH:$HOME/.local/bin"

if ! command -v terminal-browser >/dev/null 2>&1; then
	echo "terminal-browser isn't installed, so it wasn't set up"
	exit
fi

# Installs missing system libraries (apt only) and, on Ubuntu, the AppArmor profile Chromium's sandbox needs.
if [[ "$(uname -s)" == "Linux" ]] && ! terminal-browser setup; then
	echo "terminal-browser's setup didn't finish (see above). Fix that, then run this script again." >&2
fi

terminal-browser config set telemetry.usage off
terminal-browser config set telemetry.crashReports off
# In Herdr, cmd+w closes the whole Herdr tab before the browser sees it.
terminal-browser config set shortcuts.tab.close "cmd+w,ctrl+w"
