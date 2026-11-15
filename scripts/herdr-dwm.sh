#!/usr/bin/env bash
# herdr-dwm.sh -- dwm/X11 glue for herdr.
#
#   herdr-dwm.sh session [NAME]   launch or reuse the window for a herdr session
#   herdr-dwm.sh attention        jump to the agent that wants you, across sessions
#   herdr-dwm.sh list             print running sessions
#
# The model: one X window per herdr *session*, herdr tiles panes/tabs inside
# that window, dwm tiles everything else. Two herdr TUI clients attached to
# one session fight over pane geometry -- herdr has no tmux-style clamp to the
# smallest client, the last one to resize wins -- so `session` deliberately
# reuses an existing window instead of opening a second client.
#
# Each window carries an X11 instance name of herdr-<session>, which is what
# dwm rules[] and xdotool match on (WM_CLASS instance, not the class).
#
# What stock dwm does and does not let an external script do, verified against
# ~/Repositories/dwm (xmonad-parity):
#   * _NET_CURRENT_DESKTOP on root -> view(tag).  Tag switching WORKS.
#   * _NET_ACTIVE_WINDOW         -> seturgent(c, 1) only.  A script cannot
#     focus a specific window, but it CAN light the tag up in the bar, which
#     is what `attention` uses.
#   * dwm sets no _NET_WM_DESKTOP per client, so there is no way to ask which
#     tag a window is on. Pin sessions to tags with dwm rules[] instead.

set -uo pipefail

TERMINAL=${HERDR_DWM_TERMINAL:-ghostty}

die() { printf 'herdr-dwm: %s\n' "$*" >&2; exit 1; }

# Never let a missing notification daemon fail the caller.
notify() {
  command -v notify-send >/dev/null 2>&1 || return 0
  notify-send -a herdr "$1" "${2:-}" 2>/dev/null || true
}

# All sessions herdr knows about, running or not.
all_sessions() {
  herdr session list --json 2>/dev/null | jq -r '.sessions[].name'
}

running_sessions() {
  herdr session list --json 2>/dev/null | jq -r '.sessions[] | select(.running) | .name'
}

# The managed toplevel for a session's window, if one is open. xdotool matches
# unmapped helper windows too, so keep only the one X actually manages.
win_for() {
  local name=$1 id
  for id in $(xdotool search --classname "^herdr-${name}\$" 2>/dev/null); do
    if xprop -id "$id" WM_STATE 2>/dev/null | grep -q 'window state'; then
      printf '%s\n' "$id"
      return 0
    fi
  done
  return 1
}

cmd_list() {
  running_sessions
}

cmd_session() {
  local name=${1:-}

  if [ -z "$name" ]; then
    command -v rofi >/dev/null 2>&1 || die 'no session name given and rofi is not installed'
    # rofi -dmenu hands back whatever was typed when it matches nothing, so
    # this doubles as "create a new session".
    name=$(all_sessions | rofi -dmenu -i -p 'herdr session' -mesg 'type a new name to create one')
    [ -z "$name" ] && exit 0
  fi

  local win
  if win=$(win_for "$name"); then
    # Already open. Opening a second client would start the geometry fight, so
    # flag it instead and let dwm's bar show which tag it is on.
    xdotool windowactivate "$win" 2>/dev/null
    notify "herdr session '$name'" 'already open — its tag is marked urgent'
    exit 0
  fi

  exec "$TERMINAL" --x11-instance-name="herdr-${name}" -e herdr --session "$name"
}

# Walk every running session for an agent that wants attention, focus it inside
# herdr, then mark its window urgent so the dwm bar points at the right tag.
cmd_attention() {
  local want session snapshot hit pane tab workspace status

  for want in blocked "done"; do
    for session in $(running_sessions); do
      snapshot=$(herdr --session "$session" api snapshot 2>/dev/null) || continue
      hit=$(printf '%s' "$snapshot" | jq -r --arg want "$want" '
        .result.snapshot.panes[]?
        | select(.agent_status == $want)
        | [.pane_id, .tab_id, .workspace_id, .agent_status]
        | @tsv' 2>/dev/null | head -1)
      [ -z "$hit" ] && continue

      IFS=$'\t' read -r pane tab workspace status <<<"$hit"

      herdr --session "$session" workspace focus "$workspace" >/dev/null 2>&1
      herdr --session "$session" tab focus "$tab" >/dev/null 2>&1
      herdr --session "$session" agent focus "$pane" >/dev/null 2>&1

      local win
      if win=$(win_for "$session"); then
        xdotool windowactivate "$win" 2>/dev/null
      fi
      notify "herdr: agent $status" "$session — $workspace/$tab"
      exit 0
    done
  done

  notify 'herdr' 'no agent is waiting'
}

case "${1:-session}" in
  session)   shift || true; cmd_session "${1:-}" ;;
  attention) cmd_attention ;;
  list)      cmd_list ;;
  -h|--help) sed -n '2,6p' "$0" | sed 's/^# \{0,1\}//' ;;
  *)         die "unknown command '$1' (session|attention|list)" ;;
esac
