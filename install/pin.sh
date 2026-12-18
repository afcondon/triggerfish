#!/usr/bin/env bash
# Rewrite install/manifest.tsv's commit column from the checkouts around this
# one: each row is pinned to that checkout's HEAD. Run it in the tree you have
# just built Triggerfish in, so the pins are commits known to build together.
#
#   install/pin.sh
#
# It warns (and still pins) when a checkout has uncommitted changes, which the
# pin does not carry, or a HEAD that origin/main does not contain yet, which a
# stranger cannot fetch until it is pushed. It fetches nothing.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../../../.." && pwd)"
tmp="$(mktemp)"
while IFS= read -r line; do
  case "$line" in '#'*|'') printf '%s\n' "$line" >>"$tmp"; continue ;; esac
  IFS=$'\t' read -r path repo pin tier why <<<"$line"
  if [ "$pin" != "-" ]; then
    d="$root/$path"
    if [ ! -e "$d/.git" ]; then
      echo "skip: $path is not checked out; pin left at $pin" >&2
    else
      pin="$(git -C "$d" rev-parse --short=10 HEAD)"
      [ -n "$(git -C "$d" status --porcelain --untracked-files=no)" ] &&
        echo "warn: $path has uncommitted changes the pin does not carry" >&2
      git -C "$d" merge-base --is-ancestor HEAD origin/main 2>/dev/null ||
        echo "warn: $path $pin is not on origin/main yet: push it before publishing" >&2
    fi
  fi
  printf '%s\t%s\t%s\t%s\t%s\n' "$path" "$repo" "$pin" "$tier" "$why" >>"$tmp"
done <"$here/manifest.tsv"
mv "$tmp" "$here/manifest.tsv"
echo "pinned: $here/manifest.tsv"
