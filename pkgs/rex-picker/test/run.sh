#!/usr/bin/env bash
# Drives rex-picker with key presses on two isolated Rex servers, "here" and
# its host "far". Never touches the running Rex: own HOME, sockets and state.
set -uo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
bin=${REX_PICKER_BIN:-$root/bin/rex-picker}
[ -x "$bin" ] || { echo "build it first: make build" >&2; exit 1; }
# Each group runs on its own pair of servers, so the groups can run at once.
if [ $# = 0 ]; then
  fail=0; jobs=()
  for g in match find text lifecycle; do "$0" $g & jobs+=($!); done
  for j in "${jobs[@]}"; do wait "$j" || fail=1; done
  exit $fail
fi
rex=$(command -v rex)
d=$(mktemp -d /tmp/rexpick.XXXXXX)
pids=(); trap 'kill "${pids[@]}" 2>/dev/null; wait 2>/dev/null; rm -rf "$d"' EXIT
fail=0
ok() { if [ "$2" = "$3" ]; then echo "ok   $1"; else echo "FAIL $1: want [$3] got [$2]"; fail=1; fi; }

for s in here far; do
  mkdir -p "$d/$s/home" "$d/$s/state" "$d/$s/run"
  : >"$d/$s/init.lua"
done
cp "$root/rexpicker.lua" "$d/here/"; cp "$bin" "$d/rex-picker"
cat >"$d/here/init.lua" <<L
require("rexpicker").setup{ bin = "$d/rex-picker" }
L
# Rex on macOS sets HOME in a pane to the account's own, where the real host list
# is. This wrapper keeps every rex command of the picker on the test servers.
# Its name lets the last check find what is still running.
printf '#!/bin/bash\nunset REX_BLOCK REX_SESSION\nHOME="%s" REX_SERVER="%s" exec -a "%s" "%s" "$@"\n' "$d/here/home" "unix://$d/here/sock" "$d/rex" "$rex" >"$d/rex"; chmod +x "$d/rex"
for s in here far; do
  env -i HOME="$d/$s/home" PATH="$PATH" TMPDIR="$d/$s/run" SHELL=/bin/sh LANG=en_US.UTF-8 \
    REX_SERVER="unix://$d/$s/sock" REX_PICKER_DIR="$d/cache" REX_PICKER_REX="$d/rex" \
    "$rex" server run --listen "unix://$d/$s/sock" --state-dir "$d/$s/state" --config "$d/$s/init.lua" --restore=false >"$d/$s/log" 2>&1 &
  pids+=($!)
done
r() { local s=$1; shift; env -u REX_BLOCK -u REX_SESSION HOME="$d/$s/home" REX_SERVER="unix://$d/$s/sock" "$rex" --autostart=false "$@"; }
until_ok() { for _ in $(seq 60); do "$@" >/dev/null 2>&1 && return; sleep 0.05; done; return 1; }
until_ok r here ls && until_ok r far ls || { cat "$d"/*/log; exit 1; }
mkdir -p "$d/here/home/Library/Application Support/rex"
ln -s "$d/here/sock" "$d/here/home/Library/Application Support/rex/server.sock" # where `hosts` looks
r here hosts add far "unix://$d/far/sock" >/dev/null || exit 1

r here new alpha --json -- sh -c 'printf "\033]0;Invoice work\007nothing here\n"; exec sleep 600' >"$d/a.json"
a=$(jq -r .session_id "$d/a.json"); a1=$(jq -r '.initial_windows[0].block_ids[0]' "$d/a.json")
a2=$(r here split -b "$a1" --focus=false --json -- sh -c 'printf "\033]0;Build logs\007the zebra crossed\nlast line\n"; exec sleep 600' | jq -r '.block_ids[0]')
b=$(r here new beta --json -- sh -c 'printf "\033]0;Scratch\007an invoice total\n"; exec sleep 600' | tee "$d/b.json" | jq -r .session_id)
b1=$(jq -r '.initial_windows[0].block_ids[0]' "$d/b.json")
f=$(r far new gamma --json -- sh -c 'printf "\033]0;Far deploy\007platypus sighting\n"; exec sleep 600' | tee "$d/f.json" | jq -r .session_id)
f1=$(jq -r '.initial_windows[0].block_ids[0]' "$d/f.json")
f2=$(r far split -b "$f1" --json -- sh -c 'printf "\033]0;Far shell\007\n"; exec sleep 600' | jq -r '.block_ids[0]')
sleep 0.5

picker() { r here block ls -s "$a" --json | jq -r '.blocks[] | select(.label=="rex-picker") | .block_id'; }
screen() { r here capture -s "$a" -b "$(picker)" --trim 2>/dev/null; }
shows() { screen | grep -qF -- "$1"; }
gone() { [ -z "$(picker)" ]; }
focused() { r "$1" session inspect "$2" --json | jq -r '.active_window_id as $w | .windows[] | select(.window_id==$w) | .focused_block_id'; }
open() { r here focus -s "$a" "$a1" >/dev/null 2>&1; r here do -s "$a" -b "$a1" rexpicker || echo "open failed"; until_ok shows "Far deploy" || { echo "FAIL picker did not list both machines"; screen; exit 1; }; }
keys() { r here send -s "$a" -b "$(picker)" "$1"; }
enter() { r here send-key -s "$a" -b "$(picker)" enter; until_ok gone || { echo "FAIL picker stayed open"; screen; exit 1; }; sleep 0.2; }

pick() { REX_PICKER_DIR="$d/cache" REX_PICKER_REX="$d/rex" "$d/rex-picker" "$@"; }
number() { pick list | awk -F'\t' -v b="$1" '$4==b{print $1}'; }
case $1 in
match)
open; [ -n "${SHOW:-}" ] && screen
ok "lists every pane once" "$(screen | grep -cE 'Invoice work|Build logs|Scratch|Far deploy|Far shell')" 5

keys "$(number "$a2")"; enter
ok "a number goes to that pane, in the picker's own tab" "$(focused here "$a")" "$a2"
open; keys "$(number "$a1")"; enter
ok "a number goes to the other pane of that tab" "$(focused here "$a")" "$a1"

open; keys "invoice"; until_ok shows "invoice total"; [ -n "${SHOW:-}" ] && screen
ok "title match is listed above content match" "$(screen | grep -oE 'Invoice work|Scratch' | head -2 | tr '\n' ,)" "Invoice work,Scratch,"
r here send-key -s "$a" -b "$(picker)" down; sleep 0.2; enter
ok "arrow then Enter goes to the content match" "$(focused here "$b")" "$b1"

;;
find)
open; keys "zebra"; enter
ok "text on the screen finds the pane, Enter right after typing" "$(focused here "$a")" "$a2"

open; keys "platypus"; enter
ok "text on the other machine focuses its pane" "$(focused far "$f")" "$f1"

open; keys "bldlgs"; enter
ok "a fuzzy title finds the pane" "$(focused here "$a")" "$a2"


open; n=$(number "$a2"); r here send-key -s "$a" -b "$(picker)" escape; until_ok gone
r here do -s "$a" -b "$a1" rexpicker; r here send -s "$a" -b "$(picker)" "$n"$'\r'; until_ok gone; sleep 0.2
ok "keys typed before the picker is up count" "$(focused here "$a")" "$a2"
;;
text)
new() { r here window new -s "$b" --json -- sh -c "$1; exec sleep 600" | jq -r '.block_ids[0]'; }
new 'printf "\033]0;Long\007"; seq -f "%.0f \"quoted\" text to fill the scrollback of this pane" 1 40000; echo last_marker here' >/dev/null
sleep 2
ok "the newest line of a long scrollback is searched" "$(pick list last_marker | grep -c 'last_marker here')" 1
open; kill "${pids[1]}"; wait "${pids[1]}" 2>/dev/null
r here send-key -s "$a" -b "$(picker)" escape; until_ok gone; r here do -s "$a" -b "$a1" rexpicker
until_ok shows "no answer from far"; ok "a machine that does not answer is hidden, and named" "$(screen | grep -c 'Far deploy'),$(screen | grep -c 'no answer from far')" "0,1"
;;
lifecycle)
open; r here send-key -s "$a" -b "$(picker)" escape; until_ok gone; sleep 0.2
ok "Escape closes and stays" "$(focused here "$a")" "$a1"

open; r here do -s "$a" -b "$a1" rexpicker; sleep 0.5
ok "opening twice leaves one picker" "$(picker | wc -l | tr -d ' ')" 1
r here send-key -s "$a" -b "$(picker)" escape; until_ok gone

before=$(pick list | cut -f1,4 | sort); r here window new -s "$b" --json -- sleep 600 >/dev/null; open
ok "numbers stay put when a pane is added" "$(pick list | cut -f1,4 | sort | grep -cxF "$before")" 5
r here send-key -s "$a" -b "$(picker)" escape; until_ok gone
ok "cache is private" "$(stat -f %Lp "$d/cache" 2>/dev/null || stat -c %a "$d/cache")" 700
sleep 0.3; ok "nothing left running" "$(pgrep -f "^$d/rex" | wc -l | tr -d ' ')" 0
;;
esac
exit $fail
