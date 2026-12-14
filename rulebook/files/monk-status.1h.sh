#!/bin/sh
# SwiftBar plugin: what Monk found pending on its last full converge.
# Monk installs it into the SwiftBar plugin directory (the swiftbar rule);
# SwiftBar runs it hourly (the 1h in the name) and on Refresh.
#
# Reads ~/.local/share/monk/status.json, which monk-status-file.el
# writes after every full apply: pending package updates per manager
# (brew, brew cask, apt, emacs, emacs vc) and development checkouts that
# need a hand (behind the remote and deferred for a dirty tree or local
# commits, or failed).  Nothing here runs Emacs or a package manager;
# the agent's hourly converge is the cadence, and the file's age says
# how fresh the picture is.
#
# Menu bar: a dot.  Grey when there is no file or the agent has not
# run for a while; green when nothing is pending; yellow with a count
# when updates or checkouts wait; red when the last run had failures.
#
# One action: `converge' asks the running agent for a run now over its
# local socket (the same `{"op":"run"}' monk-connect sends), detached so
# SwiftBar cannot kill it before the run ends.  Upgrading is not here
# on purpose: it can ask questions, so it stays the agent's `U' key on
# a terminal.
STATUS=${MONK_STATUS_FILE:-$HOME/.local/share/monk/status.json}
SOCKET=${MONK_AGENT_SOCKET:-$HOME/.local/share/monk/agent.sock}
STALE_SECONDS=10800   # three hourly converges missed: the picture is old
RUN_WAIT=900          # a full converge with brew outdated and git fetches
SELF=$(cd "$(dirname "$0")" && pwd)/$(basename "$0")

refresh() { open -g "swiftbar://refreshallplugins"; }

case "$1" in
    converge)
        nohup "$SELF" converge-detached </dev/null >/dev/null 2>&1 &
        exit 0
        ;;
    converge-detached)
        # The agent streams one event per node and then run-end.  Two
        # traps.  Apple's nc shuts down its write side at EOF on stdin,
        # and Emacs has no half-close: the agent takes that as a hang-up
        # and drops the stream.  So nc reads its request from a fifo
        # that this script holds open until run-end has arrived.  And
        # the agent keeps the connection open after run-end (a
        # subscriber wants that), so closing the fifo is what ends nc.
        # The status file is written before run-end goes out.
        [ -S "$SOCKET" ] || { refresh; exit 0; }
        work=$(mktemp -d "${TMPDIR:-/tmp}/monk-status.XXXXXXXX") || exit 1
        mkfifo "$work/request" || { rm -rf "$work"; exit 1; }
        nc -U "$SOCKET" <"$work/request" >"$work/stream" 2>/dev/null &
        client=$!
        exec 3>"$work/request"
        printf '{"op":"run"}\n' >&3
        waited=0
        until grep -q '"event":"run-end"' "$work/stream" || [ "$waited" -ge "$RUN_WAIT" ]; do
            sleep 2
            waited=$(( waited + 2 ))
        done
        exec 3>&-
        sleep 1
        kill "$client" 2>/dev/null
        rm -rf "$work"
        refresh
        exit 0
        ;;
esac

if ! command -v jq >/dev/null 2>&1; then
    echo "● monk | color=#95a5a6 size=10"
    echo '---'
    echo "jq is not installed; brew install jq"
    exit 0
fi

if [ ! -r "$STATUS" ]; then
    echo "● monk | color=#95a5a6 size=10"
    echo '---'
    echo "no status file yet: $STATUS"
    echo "the agent writes it after its first full converge"
    echo "Converge now | bash=$SELF param1=converge terminal=false"
    echo "Refresh | refresh=true"
    exit 0
fi

failed=$(jq -r '.failed' "$STATUS")
updates=$(jq -r '.updates_count' "$STATUS")
# a repaired checkout is a pull Monk did; only deferred and failed ones wait for a hand
checkouts=$(jq -r '[.checkouts[] | select(.status != "repaired")] | length' "$STATUS")
pulled=$(jq -r '[.checkouts[] | select(.status == "repaired")] | length' "$STATUS")
when=$(jq -r '.time' "$STATUS")
# the file is UTC ISO 8601 with milliseconds; macOS date -j parses it
then_epoch=$(date -j -u -f '%Y-%m-%dT%H:%M:%S' "${when%.*}" '+%s' 2>/dev/null || echo 0)
age=$(( $(date '+%s') - then_epoch ))
pending=$(( updates + checkouts ))

if [ "$age" -gt "$STALE_SECONDS" ]; then
    echo "● monk | color=#95a5a6 size=10"
elif [ "$failed" -gt 0 ]; then
    echo "● $failed | color=#e74c3c"
elif [ "$pending" -gt 0 ]; then
    echo "● $pending | color=#f1c40f"
else
    echo "● | color=#2ecc71 size=10"
fi
echo '---'

if [ "$age" -gt "$STALE_SECONDS" ]; then
    echo "last converge $(( age / 3600 ))h ago; is the agent running? | color=#e67e22"
else
    echo "last converge $(( age / 60 ))m ago | size=11"
fi
[ "$failed" -gt 0 ] && echo "$failed failed | color=#e74c3c"

if [ "$updates" -gt 0 ]; then
    echo "$updates pending updates | color=#f1c40f"
    # one line per manager, names after it; SwiftBar wraps nothing, so
    # the names are truncated with the count that did not fit
    jq -r '.updates[] | "\(.machine)  \(.label)  \(.names | length)  \(.names | .[0:6] | join(" "))\(if (.names | length) > 6 then " +\((.names | length) - 6)" else "" end)"' "$STATUS" \
        | while IFS= read -r line; do echo "--$line | font=Menlo size=11"; done
fi

if [ "$checkouts" -gt 0 ]; then
    echo "$checkouts checkouts need a hand | color=#f1c40f"
    jq -r '.checkouts[] | select(.status != "repaired") | "\(.machine)  \(.path)  \(.status)\(if .ahead then "  ahead \(.ahead)" else "" end)\(if .dirty then "  dirty \(.dirty | length)" else "" end)"' "$STATUS" \
        | while IFS= read -r line; do echo "--$line | font=Menlo size=11"; done
fi

if [ "$pulled" -gt 0 ]; then
    echo "$pulled checkouts pulled this run | size=11"
    jq -r '.checkouts[] | select(.status == "repaired") | "\(.machine)  \(.path)"' "$STATUS" \
        | while IFS= read -r line; do echo "--$line | font=Menlo size=11"; done
fi

[ "$pending" -eq 0 ] && [ "$failed" -eq 0 ] && echo "nothing pending"

echo "Converge now | bash=$SELF param1=converge terminal=false"
echo "Refresh | refresh=true"
