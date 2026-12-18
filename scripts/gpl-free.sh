#!/usr/bin/env bash
# Triggerfish is MIT, so nothing GPL may be compiled into it. Two GPL sources
# have been in it before, and this refuses a build that brings either back:
#
#   * Littorina, Tidal's engine (GPL-3; docs/kb/plans/gpl-boundary-review.md).
#     Every Tidal evaluation is the rig's (Architeuthis): spago.yaml must not
#     name it, and nothing here may import `Tidal.*` or `Haskell.*`.
#   * Mutable Instruments' Grids (GPL-3.0-or-later). A port of its drum-map
#     engine (EvaluateDrums / ReadDrumMap, avrlib's U8Mix) and its 25 drum-map
#     tables lived in reef as Reef.Balistes.Engine and .Tables until
#     2026-12-18, when Balistes was made without them. Neither the modules, nor
#     the firmware's names for that code, nor the table bytes may come back,
#     here or in reef, which this repository takes by path.
#
# It also refuses one thing that is not GPL but is not ours either: the 14
# Zularic Repetitor patterns transcribed from Noise Engineering's manual
# (Architeuthis's zr_african library, removed 2026-12-18). They are found by
# the library's names and by pattern names no other rhythm here uses.
#
#   scripts/gpl-free.sh               the sources (this repository's and reef's)
#   scripts/gpl-free.sh public/*.js   also these files (the bundles, once built)
#
# Run from the repository root (the Makefile's gpl-free and bundles do).
set -uo pipefail

fail=0
refuse() { echo "✗ $1"; fail=1; }

# reef, where spago.yaml says it is
reef="$(awk '/^    reef:/ { getline; sub(/.*path: */, ""); print; exit }' spago.yaml)"
reef_dirs=()
if [ -n "$reef" ] && [ -d "$reef/src" ]; then
  for d in src test conformance; do [ -d "$reef/$d" ] && reef_dirs+=("$reef/$d"); done
else
  refuse "cannot find reef's sources (spago.yaml's reef path: '${reef:-none}'), so cannot check them"
fi

# Littorina
if grep -n 'littorina' spago.yaml; then refuse "spago.yaml names littorina"; fi
if grep -rnE '^import (Tidal|Haskell)\.' src test; then refuse "Littorina's modules imported above"; fi

# Grids: the modules, by name
if grep -rnE '(Reef|Triggerfish)\.Balistes\.(Engine|Tables)\b' src test "${reef_dirs[@]}"; then
  refuse "a Grids module (Balistes.Engine or Balistes.Tables) named above"
fi
# the firmware's names for the ported code
if grep -rnE '\b(readDrumMap|ReadDrumMap|EvaluateDrums|evaluateDrums|u8Mix|U8Mix|drumMapIx)\b' src test "${reef_dirs[@]}"; then
  refuse "Grids' drum-map code named above"
fi
# The table bytes, wherever they appear and however they are spaced: the first
# twelve bytes of two of the 25 nodes, as a fingerprint.
fingerprints='255,\s*0,\s*0,\s*0,\s*0,\s*0,\s*145,\s*0,\s*0,\s*0,\s*0,\s*0,\s*218|229,\s*0,\s*25,\s*0,\s*102,\s*0,\s*25,\s*0,\s*204,\s*0,\s*25,\s*0'
hits="$( { find src test "${reef_dirs[@]}" -type f; for f in "$@"; do [ -f "$f" ] && echo "$f"; done; } \
  | while read -r f; do perl -0ne "exit 1 if /$fingerprints/" "$f" || echo "$f"; done )"
if [ -n "$hits" ]; then
  echo "$hits"
  refuse "Grids' drum-map table bytes in the files above"
fi

# The transcribed Repetitor patterns
zr='zr_african|repetitor_library_zr|Zularic|\bJhaptal|\bChachar\b|\bKRoboto\b'
if grep -rniE "$zr" src test "${reef_dirs[@]}" "$@" 2>/dev/null; then
  refuse "the transcribed Zularic Repetitor patterns named above (not GPL, but not ours)"
fi

[ $fail = 0 ] || exit 1
echo "✓ no Littorina, no Grids, no transcribed Repetitor patterns"
