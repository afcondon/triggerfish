#!/usr/bin/env bash
# Clone the repositories Triggerfish builds from, around this checkout, at the
# layout the builds expect: they find each other by RELATIVE path (spago
# `path:` pins, Makefiles, the /geode/ mount), so the tree must match
# install/manifest.tsv exactly. The root of that tree (the Atlantis root) is
# the directory three levels above this checkout, which must therefore sit at
# <root>/music/live-coding/triggerfish.
#
#   install/clone.sh                     the triggerfish tier, at the pinned commits
#   install/clone.sh --tier atlantis     also the engine, Link and MIDI out
#   install/clone.sh --tier modular      also the Eurorack side (needs the hardware)
#   install/clone.sh --latest            each repository's main instead of its pin
#   install/clone.sh --from DIR          clone from DIR/<path> (a tree laid out the
#                                        same way, e.g. a mirror) instead of GitHub
#   install/clone.sh --update            also move checkouts that already exist
#
# Re-runnable. A checkout that already exists is left as it is and reported,
# unless --update is given; even then a checkout with uncommitted changes is
# never moved.
set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
self="$(cd "$here/.." && pwd)"
case "$self" in
  */music/live-coding/triggerfish) ;;
  *) cat >&2 <<EOF
This checkout is at $self, but the builds expect it at
<root>/music/live-coding/triggerfish, with every other repository placed
relative to <root>. Clone it there, for example:

  git clone https://github.com/afcondon/triggerfish ~/atlantis/music/live-coding/triggerfish
  ~/atlantis/music/live-coding/triggerfish/install/clone.sh
EOF
     exit 2 ;;
esac
root="$(cd "$self/../../.." && pwd)"

tier=triggerfish; latest=0; update=0; from=""
while [ $# -gt 0 ]; do
  case "$1" in
    --tier) tier="${2:?--tier needs triggerfish, atlantis or modular}"; shift 2 ;;
    --latest) latest=1; shift ;;
    --update) update=1; shift ;;
    --from) from="$(cd "${2:?--from needs a directory}" && pwd)"; shift 2 ;;
    -h|--help) sed -n '2,20p' "$0"; exit 0 ;;
    *) echo "unknown argument: $1 (see --help)" >&2; exit 2 ;;
  esac
done
case "$tier" in
  triggerfish) want="triggerfish" ;;
  atlantis) want="triggerfish atlantis" ;;
  modular) want="triggerfish atlantis modular" ;;
  *) echo "--tier must be triggerfish, atlantis or modular" >&2; exit 2 ;;
esac

echo "Atlantis root: $root (tier: $tier)"
grep -v '^#' "$here/manifest.tsv" | while IFS=$'\t' read -r path repo pin row_tier _why; do
  [ -n "$path" ] || continue
  case " $want " in *" $row_tier "*) ;; *) continue ;; esac
  [ "$pin" = "-" ] && continue   # this checkout
  dest="$root/$path"
  if [ -n "$from" ]; then src="$from/$path"; else src="https://github.com/$repo.git"; fi
  note=""
  if [ -e "$dest/.git" ]; then
    if [ $update = 0 ]; then
      note="(already here; left as it is)"
    elif [ -n "$(git -C "$dest" status --porcelain --untracked-files=no)" ]; then
      note="(already here, with uncommitted changes: NOT moved)"
    else
      git -C "$dest" fetch -q origin
      if [ $latest = 1 ]; then
        git -C "$dest" checkout -q main && git -C "$dest" merge -q --ff-only origin/main
      else
        git -C "$dest" checkout -q "$pin"
      fi
    fi
  else
    mkdir -p "$(dirname "$dest")"
    git clone -q "$src" "$dest"
    if [ $latest = 1 ]; then
      git -C "$dest" checkout -q main
    else
      git -C "$dest" checkout -q "$pin"
    fi
  fi
  head="$(git -C "$dest" rev-parse --short=10 HEAD)"
  mark=""; [ $latest = 0 ] && [ "$head" != "$pin" ] && mark="  (pin $pin)"
  printf '%-58s %-11s %s%s %s\n' "$path" "$row_tier" "$head" "$mark" "$note"
done
