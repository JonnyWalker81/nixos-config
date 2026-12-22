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

REMOTE_CMD="set -euo pipefail
cd '$CIPHER_REPO'
echo '==> git pull'
git pull --ff-only
echo '==> nixos-rebuild switch --flake .#${CIPHER_FLAKE_ATTR}'
sudo nixos-rebuild switch --flake '.#${CIPHER_FLAKE_ATTR}'"

log "Running rebuild on $CIPHER_SERVER (watch block in Rex app)"
rex -S "$CIPHER_SERVER" run -s "$SESSION_ID" --wait -- \
  bash -lc "$REMOTE_CMD"

log "Done."
