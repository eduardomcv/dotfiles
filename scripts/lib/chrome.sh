#!/usr/bin/env bash

CHROME_MCP_NAME="chrome-devtools"
CHROME_MCP_LAUNCHER="$HOME/.agents/bin/chrome-devtools-mcp"

function chrome_installed() {
	if [[ "$(uname -s)" == "Darwin" ]]; then
		brew list --cask google-chrome >/dev/null 2>&1
	else
		command -v google-chrome-stable >/dev/null 2>&1
	fi
}

# Reads only this server's entry: the file also holds the Claude account and project history.
function chrome_mcp_entry() {
	jq -c --arg name "$CHROME_MCP_NAME" '.mcpServers[$name] // empty' \
		"${CLAUDE_CONFIG_DIR:-$HOME}/.claude.json" 2>/dev/null || true
}

function chrome_mcp_registered() {
	chrome_mcp_entry | jq -e --arg launcher "$CHROME_MCP_LAUNCHER" \
		'.command == $launcher and (.args // []) == []' >/dev/null 2>&1
}
