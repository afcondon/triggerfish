# License Notice

Triggerfish is licensed under the **MIT License** (SPDX: `MIT`). The full
text is in `LICENSE`.

## Why not the GPL

Triggerfish does not compile in **Littorina** (`afcondon/littorina`), Tidal's
pattern engine, which is GPL-3.0-or-later because TidalCycles (Alex McLean
and contributors) is. Every Tidal evaluation happens on the rig, in
Architeuthis (GPL), which Triggerfish reaches only over its WebSocket: the
rig evaluates, the browser shows (`docs/kb/plans/gpl-boundary-review.md`).
`make gpl-free`, which every build runs, refuses a build that imports
Littorina's modules or names it in `spago.yaml`.

In the browser, a Vetula card plays through `Vetula.Plain`, a small model of
cycles written for Vetula; mini-notation and the rest of Tidal's patterning
sound only on the rig.

## Earlier versions

From 2026-10-08 until the commit that added this notice, Triggerfish was
published under GPL-3.0-or-later, because it then compiled Littorina in (and
before 2026-10-01, a vendored copy of the same engine). Copies obtained under
those terms keep them. Its dependencies — reef, binnacle, harmonia,
geode-web — are permissively licensed and never imported Littorina.

## Third-party material

- `public/img/verrill-architeuthis-1882.webp` — A. E. Verrill, 1882; public
  domain (see `public/img/CREDITS.md`).
