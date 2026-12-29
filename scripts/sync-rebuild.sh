#!/usr/bin/env bash
# Update rex-mail and rex-scout, rebuild this mac, commit+push any nixos-config
# changes, then pull + rebuild on cipher and the contabo VPS, at the same time,
# via their Rex servers (no ssh).
#
# Usage:
#   sync-rebuild.sh [commit message]
#
# If a commit message is given and the working tree is dirty, all changes under
# nixos-config are staged and committed. With no message, the script refuses to
# commit a dirty tree and tells you to either commit manually first or re-run
# with a message. The update changes flake.lock, so it needs a message too and is
# left out without one.
#
# Order matters: we rebuild locally first so a broken config fails here before
# touching the remote, cipher or the VPS.
#
# Remote execution uses `rex -S SERVER run --wait`, so each pull + rebuild runs
# in a new Rex block on that machine (visible in the Rex app) and this script
# blocks on its exit status. The blocks go in a session named "sync-rebuild",
# created on the first run. If one machine fails, the other still finishes, and
# the script then exits with an error.

set -euo pipefail

REPO="${HOME}/nixos-config"
MAC_FLAKE="${REPO}#macbook-phantom"
CIPHER_SERVER="${CIPHER_SERVER:-cipher}"
CIPHER_REPO="${CIPHER_REPO:-/home/cipher/nixos-config}"
CIPHER_FLAKE_ATTR="${CIPHER_FLAKE_ATTR:-vm-aarch64-prl}"
VPS_SERVER="${VPS_SERVER:-contabo}"
VPS_REPO="${VPS_REPO:-/home/memento/nixos-config}"
VPS_FLAKE_ATTR="${VPS_FLAKE_ATTR:-contabo}"
REX_SESSION_LABEL="${REX_SESSION_LABEL:-sync-rebuild}"

log() { printf '\033[1;34m==>\033[0m %s\n' "$*"; }
die() { printf '\033[1;31merror:\033[0m %s\n' "$*" >&2; exit 1; }

COMMIT_MSG="${1:-}"

cd "$REPO"

# ---------- 1. Update rex-mail and rex-scout ----------
if [[ -n "$COMMIT_MSG" ]]; then
  log "Updating rex-mail and rex-scout"
  nix flake update rex-mail rex-scout \
    || log "Could not update rex-mail and rex-scout, keeping the versions in flake.lock"
fi

# ---------- 2. Rebuild mac ----------
log "Rebuilding darwin: $MAC_FLAKE"
sudo darwin-rebuild switch --flake "$MAC_FLAKE"

# ---------- 3. Commit + push ----------
if [[ -n "$(git status --porcelain)" ]]; then
  if [[ -z "$COMMIT_MSG" ]]; then
    die "working tree is dirty but no commit message was given; re-run: $0 \"message\""
  fi
  log "Committing changes: $COMMIT_MSG"
  git add -A
  git status --short
  git commit -m "$COMMIT_MSG"
fi

if [[ -n "$(git log '@{u}..HEAD' 2>/dev/null)" ]]; then
  log "Pushing to origin"
  git push
else
  log "Nothing to push"
fi

# ---------- 4. Pull + rebuild on cipher and the VPS via Rex ----------
# rebuild_remote SERVER REPO FLAKE_ATTR
# Runs in a subshell (see below), so `die` ends only this machine's rebuild.
rebuild_remote() {
  local server="$1" repo="$2" attr="$3"
  local session_id remote_cmd block_id

  session_id="$(rex -S "$server" ls --json \
    | jq -r --arg l "$REX_SESSION_LABEL" '.sessions[] | select(.label == $l) | .session_id' \
    | head -n1)"
  if [[ -z "$session_id" ]]; then
    log "$server: creating rex session '$REX_SESSION_LABEL'"
    session_id="$(rex -S "$server" new "$REX_SESSION_LABEL")"
  fi

  # Local edits on the machine block the pull, so they are stashed first (never
  # dropped): the pushed commit is the source of truth for this sync.
  remote_cmd="set -euo pipefail
cd '$repo'
if [[ -n \"\$(git status --porcelain)\" ]]; then
  echo '==> stashing local changes on $server (restore with: git stash pop)'
  git status --short
  git stash push -u -m \"sync-rebuild \$(date +%Y-%m-%dT%H:%M:%S)\"
fi
echo '==> git pull'
git pull --ff-only
echo '==> nixos-rebuild switch --flake .#${attr}'
sudo nixos-rebuild switch --flake '.#${attr}'"

  log "$server: pulling and rebuilding in $session_id (watch block in Rex app)"
  RUN_OUT="$(mktemp)"
  trap 'rm -f "$RUN_OUT"' EXIT
  if ! rex -S "$server" run -s "$session_id" --wait -- \
    bash -lc "$remote_cmd" >"$RUN_OUT"; then
    block_id="$(grep -o 'block:[0-9a-f-]*' "$RUN_OUT" | head -n1 || true)"
    if [[ -n "$block_id" ]]; then
      printf '\033[1;31m--- last output from %s on %s ---\033[0m\n' "$block_id" "$server" >&2
      rex -S "$server" capture -b "$block_id" 2>/dev/null | grep -v '^[[:space:]]*$' | tail -n 40 >&2 || true
    fi
    die "rebuild on $server failed"
  fi
  log "$server: rebuilt"
}

# Background jobs ignore Ctrl+C, so pass it on to them.
trap 'trap - INT; kill 0' INT

rebuild_remote "$CIPHER_SERVER" "$CIPHER_REPO" "$CIPHER_FLAKE_ATTR" &
CIPHER_PID=$!
rebuild_remote "$VPS_SERVER" "$VPS_REPO" "$VPS_FLAKE_ATTR" &
VPS_PID=$!

FAILED=()
wait "$CIPHER_PID" || FAILED+=("$CIPHER_SERVER")
wait "$VPS_PID" || FAILED+=("$VPS_SERVER")
if (( ${#FAILED[@]} )); then
  die "not rebuilt: ${FAILED[*]}"
fi

log "Done."
