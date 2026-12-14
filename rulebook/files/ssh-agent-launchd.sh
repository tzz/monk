#!/bin/sh
# Runs the Homebrew ssh-agent under launchd (Monk job homebrew.ssh-agent,
# the rulebook's ssh-agent rule).  The socket gets a fresh private directory on every
# start, as the stock agent's does: no fixed path that any process running
# as this user could guess.  The one place that knows the path is launchd's
# environment, set here before the agent starts, so every GUI app started
# afterwards inherits it and every other consumer asks
# `launchctl getenv SSH_AUTH_SOCK'.
#
# Apps that macOS starts in parallel at login can still be ahead of this;
# an early-init file and a zshenv ask launchd themselves.
#
# Argument: AGENT, the ssh-agent binary.
agent=$1

# TMPDIR on macOS is per user and itself unpredictable ($(getconf
# DARWIN_USER_TEMP_DIR)); launchd gives this job the same one the user has.
base=${TMPDIR:-/tmp}
directory=$(mktemp -d "${base%/}/ssh-agent.XXXXXXXXXX") || exit 1
chmod 700 "$directory"
socket=$directory/agent

cleanup() { rm -rf "$directory"; }
trap cleanup EXIT INT TERM

/bin/launchctl setenv SSH_AUTH_SOCK "$socket"
"$agent" -D -a "$socket"
