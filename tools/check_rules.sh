#!/usr/bin/env bash
# ==============================================================================
# tools/check_rules.sh — Check agent rulebooks against the pinned hub commit
# ==============================================================================
# Read-only. It never moves the .rules-hub pin, never checks out a different hub
# commit and never rewrites .claude/rules or .agents/rules (data-pipelines
# rulebook, Principle 5: pinned dependencies). It reports:
#   1. the hub commit recorded in this repository (the pin);
#   2. whether the .rules-hub checkout is at that pin;
#   3. whether .claude/rules/ and .agents/rules/ match the rulebooks at the pin;
#   4. with --remote: whether the hub's origin/main is ahead of the pin.
#
# Usage: tools/check_rules.sh [--remote] [--strict]
#   --remote  fetch the hub's origin (network) to check whether main is ahead.
#             Fetching updates remote-tracking refs only; the pin is unchanged.
#   --strict  exit 1 if the checkout or the installed rules drift from the pin
#             (default: report only, exit 0).
#
# Updating the pin is a deliberate, committed change, done by hand:
#   git -C .rules-hub fetch origin && git -C .rules-hub checkout origin/main
#   bash .rules-hub/install-rules.sh . copy
#   git add .rules-hub .claude/rules .agents/rules CLAUDE.md AGENTS.md
#   git commit
# (On Google Drive, `git add .rules-hub` may not see the move; stage it with
#  git update-index --cacheinfo 160000,<sha>,.rules-hub)
# Do not run `git submodule update` on .rules-hub before that commit: it resets
# the hub to the old pin.
# ==============================================================================
set -uo pipefail

REMOTE=0
STRICT=0
for arg in "$@"; do
  case "$arg" in
    --remote) REMOTE=1 ;;
    --strict) STRICT=1 ;;
    *) echo "Usage: $0 [--remote] [--strict]" >&2; exit 2 ;;
  esac
done

REPO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd -P)"
cd "$REPO_DIR" || exit 2

HUB=".rules-hub"
DRIFT=0
say()  { echo ">>> [rules] $*"; }
warn() { echo ">>> [rules] WARNING: $*"; }

if ! command -v git >/dev/null 2>&1 || ! git rev-parse --git-dir >/dev/null 2>&1; then
  say "no git repository available; cannot check rulebooks against the pin."
  exit 0
fi

PIN="$(git ls-tree HEAD "$HUB" 2>/dev/null | awk '$2 == "commit" { print $3 }')"
if [ -z "$PIN" ]; then
  warn "no $HUB pin recorded in HEAD; cannot check rulebooks."
  [ "$STRICT" -eq 1 ] && exit 1
  exit 0
fi
say "pinned agent-rules-hub commit: ${PIN:0:7}"

STAGED="$(git ls-files -s "$HUB" 2>/dev/null | awk '{ print $2 }')"
if [ -n "$STAGED" ] && [ "$STAGED" != "$PIN" ]; then
  say "note: a different pin (${STAGED:0:7}) is staged but not committed."
fi

if ! git -C "$HUB" rev-parse --git-dir >/dev/null 2>&1; then
  warn "$HUB is not checked out; run: git submodule update --init $HUB"
  [ "$STRICT" -eq 1 ] && exit 1
  exit 0
fi

CHECKOUT="$(git -C "$HUB" rev-parse HEAD 2>/dev/null)"
if [ "$CHECKOUT" != "$PIN" ]; then
  warn "$HUB checkout is at ${CHECKOUT:0:7}, not the pin ${PIN:0:7}."
  DRIFT=1
fi

if ! git -C "$HUB" cat-file -e "${PIN}^{commit}" 2>/dev/null; then
  warn "pinned commit ${PIN:0:7} is not available in $HUB; fetch the hub to check the rulebooks."
  [ "$STRICT" -eq 1 ] && exit 1
  exit 0
fi

# Compare installed rulebooks with the rulebooks at the pin (not the checkout).
PIN_RULES="$(git -C "$HUB" ls-tree --name-only "$PIN" rules/ | grep '\.md$' | sed 's#^rules/##')"
for dir in .claude/rules .agents/rules; do
  for name in $PIN_RULES; do
    if [ ! -f "$dir/$name" ]; then
      warn "$dir/$name is missing (present at the pin)."
      DRIFT=1
    elif ! cmp -s <(git -C "$HUB" show "$PIN:rules/$name" | tr -d '\r') <(tr -d '\r' < "$dir/$name"); then
      # Line endings are ignored: on Windows checkouts get CRLF, the pinned blobs have LF.
      warn "$dir/$name differs from the pin."
      DRIFT=1
    fi
  done
  if [ -d "$dir" ]; then
    for f in "$dir"/*.md; do
      [ -e "$f" ] || continue
      name="$(basename "$f")"
      printf '%s\n' $PIN_RULES | grep -qxF "$name" || say "note: $dir/$name is not a hub rulebook (project-local)."
    done
  fi
done

if [ "$DRIFT" -eq 0 ]; then
  say "checkout and installed rulebooks match the pin."
fi

if [ "$REMOTE" -eq 1 ]; then
  if git -C "$HUB" fetch -q origin 2>/dev/null; then
    AHEAD="$(git -C "$HUB" rev-list --count "$PIN..origin/main" 2>/dev/null || echo "?")"
    if [ "$AHEAD" = "0" ]; then
      say "hub origin/main is not ahead of the pin."
    else
      say "hub origin/main is $AHEAD commit(s) ahead of the pin; not binding until the pin is updated and committed."
      git -C "$HUB" log --oneline "$PIN..origin/main" 2>/dev/null | sed 's/^/>>> [rules]   /'
    fi
  else
    say "could not fetch the hub's origin; skipped the check for a newer hub main."
  fi
fi

if [ "$DRIFT" -ne 0 ] && [ "$STRICT" -eq 1 ]; then
  exit 1
fi
exit 0
