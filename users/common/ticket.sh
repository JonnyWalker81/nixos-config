# ticket: start work on a ticket in the join workspace.
#
#   ticket OPP-412 fix print margins      # komodo worktree OPP-412-fix-print-margins
#   ticket -r join-brain BUILD-300 spec   # a worktree of another workspace repo
#   ticket OPP-412                        # back to OPP-412's session or worktree
#   ticket caching spike                  # no ticket: worktree caching-spike
#   ticket -S local OPP-412 ...           # on this machine instead of cipher
#   ticket -S shadow-labs.jackal-gamut.ts.net OPP-412 ...   # on another Rex host
#
# It runs anywhere Rex does. It makes a Rex session named "<KEY> <slug>" on the
# host (cipher unless -S or $TICKET_HOST says otherwise) and shows it in the Rex
# app; if that session is already open it only shows it. When the first word
# is not a ticket key (letters, a dash, digits), there is no ticket: the words
# are the session's title and the worktree is <slug> on branch jon/<slug>. The session's first
# tab runs `ticket --setup` on the host, which
#   - makes (or reuses) the worktree <workspace>/worktrees/<repo>/<KEY>-<slug>
#     on a new branch jon/<KEY>-<slug> from the remote default branch, as the
#     workspace's .claude/rules/worktrees.md asks (always --no-track),
#   - opens Neovim at the worktree root in a second tab,
#   - and becomes Claude in the workspace root.
# The host needs `ticket`, git, claude and nvim; <workspace> is
# $JOIN_WORKSPACE or ~/Repositories/join-workspace there.

usage() {
  cat >&2 <<'EOF'
usage: ticket [-S HOST|local] [-r REPO] KEY [slug words...]
       ticket [-S HOST|local] [-r REPO] title words...
  ticket OPP-412 fix print margins      # komodo worktree OPP-412-fix-print-margins, on cipher
  ticket -r join-brain BUILD-300 spec   # a worktree of another workspace repo
  ticket OPP-412                        # back to OPP-412's session or worktree
  ticket caching spike                  # no ticket: session "caching spike", worktree caching-spike
  ticket -S local OPP-412 ...           # on this machine instead of cipher
EOF
  exit "${1:-2}"
}

setup=false
if [ "${1:-}" = --setup ]; then
  setup=true
  shift
fi

host="${TICKET_HOST:-cipher}"
repo=komodo
while getopts "S:r:h" opt; do
  case "$opt" in
    S) host="$OPTARG" ;;
    r) repo="$OPTARG" ;;
    h) usage 0 ;;
    *) usage ;;
  esac
done
shift $((OPTIND - 1))
[ $# -ge 1 ] || usage

# A ticket key is letters, a dash and digits (OPP-412); anything else starts a
# title, and the session has no ticket.
key=""
if [[ "$1" =~ ^[A-Za-z][A-Za-z0-9]*-[0-9]+$ ]]; then
  key="$(printf '%s' "$1" | tr '[:lower:]' '[:upper:]')"
  shift
fi
words=("$@")
title="${words[*]}"
# "fix Print margins!" -> "fix-print-margins"
slug="$(printf '%s' "$title" | tr '[:upper:]' '[:lower:]' | sed -E 's/[^a-z0-9]+/-/g; s/^-+//; s/-+$//')"
if [ -z "$key" ] && [ -z "$slug" ]; then
  echo "ticket: \"$title\" has no letters or digits to name a worktree" >&2
  usage
fi

# ---------------------------------------------------------------- launcher

rexh() {
  if [ "$host" = local ]; then rex "$@"; else rex -S "$host" "$@"; fi
}

# Show a session in every Rex app connected to the host's server.
show() {
  rexh client ls --json 2>/dev/null |
    jq -r '.clients[]? | select(.info.kind == "app") | .client_id' |
    while read -r client; do
      rexh -C "$client" "do" session.select "session_id=$1" >/dev/null 2>&1 || true
    done
}

if ! $setup; then
  sessions="$(rexh ls --json)"
  if [ -z "$key" ]; then
    label="$title"
    open="$(jq -r --arg l "$label" '.sessions[] | select(.label == $l) | .session_id' <<<"$sessions")"
  elif [ -n "$slug" ]; then
    label="$key $slug"
    open="$(jq -r --arg l "$label" '.sessions[] | select(.label == $l) | .session_id' <<<"$sessions")"
  else
    # No slug: the ticket's one open session, whatever its slug.
    open="$(jq -r --arg k "$key" '.sessions[] | select(.label == $k or (.label | startswith($k + " "))) | .session_id' <<<"$sessions")"
    if [ "$(grep -c . <<<"$open" || true)" -gt 1 ]; then
      echo "ticket: $key has several sessions on $host; name one with its slug:" >&2
      jq -r --arg k "$key" '.sessions[] | select(.label == $k or (.label | startswith($k + " "))) | "  " + .label' <<<"$sessions" >&2
      exit 1
    fi
    label="$key"
  fi
  if [ -n "$open" ]; then
    label="$(jq -r --arg id "$open" '.sessions[] | select(.session_id == $id) | .label' <<<"$sessions")"
    echo "ticket: session \"$label\" is already open on $host"
    show "$open"
    exit 0
  fi
  session="$(rexh new "$label" --window claude --json -- ticket --setup -r "$repo" ${key:+"$key"} "${words[@]}" | jq -r '.session_id')"
  show "$session"
  echo "ticket: session \"$label\" on $host; its first tab makes the worktree, then starts Claude"
  exit 0
fi

# ---------------------------------------------------------------- setup (on the host, in the session)

# Leave a shell in the tab so the error stays readable.
fail() {
  echo "ticket: $*" >&2
  echo "ticket: no worktree was opened; this is a plain shell." >&2
  exec "${SHELL:-bash}" -l
}

workspace="${JOIN_WORKSPACE:-$HOME/Repositories/join-workspace}"
user="${TICKET_BRANCH_USER:-jon}"
if [ "$repo" = join-workspace ]; then repo_dir="$workspace"; else repo_dir="$workspace/$repo"; fi
[ -e "$repo_dir/.git" ] || fail "no repo at $repo_dir"
trees="$workspace/worktrees/$repo"

if [ -z "$key" ]; then
  name="$slug"
elif [ -n "$slug" ]; then
  name="$key-$slug"
else
  # No slug: reuse the ticket's only worktree, or name it after the key alone.
  shopt -s nullglob
  existing=()
  for d in "$trees/$key" "$trees/$key"-*; do [ -d "$d" ] && existing+=("$d"); done
  shopt -u nullglob
  if [ "${#existing[@]}" -gt 1 ]; then
    fail "$key has several worktrees ($(for d in "${existing[@]}"; do printf '%s ' "${d##*/}"; done)); run ticket with a slug"
  fi
  if [ "${#existing[@]}" -eq 1 ]; then name="${existing[0]##*/}"; else name="$key"; fi
fi
tree="$trees/$name"
branch="$user/$name"

if [ -d "$tree" ]; then
  echo "ticket: using the existing worktree $tree"
else
  git -C "$repo_dir" fetch origin || fail "git fetch failed in $repo_dir"
  default="$(git -C "$repo_dir" symbolic-ref --short refs/remotes/origin/HEAD 2>/dev/null || echo origin/main)"
  if git -C "$repo_dir" show-ref --verify --quiet "refs/heads/$branch"; then
    echo "ticket: branch $branch exists; checking it out in a new worktree"
    git -C "$repo_dir" worktree add "$tree" "$branch" || fail "git worktree add failed"
  else
    git -C "$repo_dir" worktree add --no-track "$tree" -b "$branch" "$default" || fail "git worktree add failed"
  fi
  if [ "$repo" = komodo ]; then
    echo "ticket: komodo worktrees also need .env, mise install and make install (solve-ticket Phase 9)"
  fi
fi

# The session is "<KEY> <slug>", from the worktree's name, so reruns find it.
# Without a ticket the launcher already named it with the title.
if [ -n "$key" ]; then
  rest="${name#"$key"}"
  rest="${rest#-}"
  rex session rename "$key${rest:+ $rest}" >/dev/null 2>&1 || true
fi

rex window new nvim --cwd "$tree" --focus=false -- nvim >/dev/null || fail "could not open the Neovim tab"
cd "$workspace" || fail "no workspace at $workspace"
exec claude
