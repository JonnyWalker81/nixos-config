#!/usr/bin/env bash
# Rebuild this mac, commit+push any nixos-config changes, then pull + rebuild
# on cipher via its Rex server (no ssh).
#
# Usage:
#   sync-rebuild.sh [commit message]
#
# If a commit message is given and the working tree is dirty, all changes under
# nixos-config are staged and committed. With no message, the script refuses to
# commit a dirty tree and tells you to either commit manually first or re-run
# with a message.
#
# Order matters: we rebuild locally first so a broken config fails here before
# touching the remote or cipher.
#
# Remote execution uses `rex -S cipher run --wait`, so the pull + rebuild runs
# in a new Rex block on cipher (visible in the Rex app) and this script blocks
# on its exit status. Needs REX_SYNC_SESSION, or an existing session on the
# cipher server to reuse — the first run creates one named "sync-rebuild".

set -euo pipefail

REPO="${HOME}/nixos-config"
MAC_FLAKE="${REPO}#macbook-phantom"
CIPHER_SERVER="${CIPHER_SERVER:-cipher}"
CIPHER_REPO="${CIPHER_REPO:-/home/cipher/nixos-config}"
CIPHER_FLAKE_ATTR="${CIPHER_FLAKE_ATTR:-vm-aarch64-prl}"
REX_SESSION_LABEL="${REX_SESSION_LABEL:-sync-rebuild}"

log() { printf '\033[1;34m==>\033[0m %s\n' "$*"; }
die() { printf '\033[1;31merror:\033[0m %s\n' "$*" >&2; exit 1; }

COMMIT_MSG="${1:-}"

cd "$REPO"

# ---------- 1. Rebuild mac ----------
log "Rebuilding darwin: $MAC_FLAKE"
sudo darwin-rebuild switch --flake "$MAC_FLAKE"

# ---------- 2. Commit + push ----------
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

# ---------- 3. Pull + rebuild on cipher via Rex ----------
log "Locating rex session on $CIPHER_SERVER (label: $REX_SESSION_LABEL)"
SESSION_ID="$(rex -S "$CIPHER_SERVER" ls --json \
  | jq -r --arg l "$REX_SESSION_LABEL" '.sessions[] | select(.label == $l) | .session_id' \
  | head -n1)"

if [[ -z "$SESSION_ID" ]]; then
  log "Creating rex session '$REX_SESSION_LABEL' on $CIPHER_SERVER"
  SESSION_ID="$(rex -S "$CIPHER_SERVER" new "$REX_SESSION_LABEL")"
fi
log "Using session $SESSION_ID"

# Local edits on cipher block the pull, so they are stashed first (never
# dropped): the pushed commit is the source of truth for this sync.
REMOTE_CMD="set -euo pipefail
cd '$CIPHER_REPO'
if [[ -n \"\$(git status --porcelain)\" ]]; then
  echo '==> stashing local changes on cipher (restore with: git stash pop)'
  git status --short
  git stash push -u -m \"sync-rebuild \$(date +%Y-%m-%dT%H:%M:%S)\"
fi
echo '==> git pull'
git pull --ff-only
echo '==> nixos-rebuild switch --flake .#${CIPHER_FLAKE_ATTR}'
sudo nixos-rebuild switch --flake '.#${CIPHER_FLAKE_ATTR}'"

log "Running rebuild on $CIPHER_SERVER (watch block in Rex app)"
RUN_OUT="$(mktemp)"
trap 'rm -f "$RUN_OUT"' EXIT
if ! rex -S "$CIPHER_SERVER" run -s "$SESSION_ID" --wait -- \
  bash -lc "$REMOTE_CMD" | tee "$RUN_OUT"; then
  BLOCK_ID="$(grep -o 'block:[0-9a-f-]*' "$RUN_OUT" | head -n1 || true)"
  if [[ -n "$BLOCK_ID" ]]; then
    printf '\033[1;31m--- last output from %s on %s ---\033[0m\n' "$BLOCK_ID" "$CIPHER_SERVER" >&2
    rex -S "$CIPHER_SERVER" capture -b "$BLOCK_ID" 2>/dev/null | grep -v '^[[:space:]]*$' | tail -n 40 >&2 || true
  fi
  die "rebuild on $CIPHER_SERVER failed"
fi

log "Done."
