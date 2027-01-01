#!/usr/bin/env bash
# Sets terminal-browser's settings. The app writes that file itself, so it isn't linked from here.
# Safe to run again.

set -euo pipefail

if ! command -v terminal-browser >/dev/null 2>&1; then
	echo "terminal-browser isn't installed, so it wasn't set up"
	exit
fi

terminal-browser config set telemetry.usage off
terminal-browser config set telemetry.crashReports off
# In Herdr, cmd+w closes the whole Herdr tab before the browser sees it.
terminal-browser config set shortcuts.tab.close "cmd+w,ctrl+w"
