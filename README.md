# Triggerfish

Direct-manipulation instruments for live music: sequencers and polysignal
generators you play by dragging and turning rather than by typing.

Each instrument starts as a copy of a piece of hardware and then does what the
rack would make you patch cables and buy modules for:

- **Odonus** is a grid sequencer in the manner of René, with the Fugue Machine's
  move added: several playheads cross one shared grid, each at its own speed,
  direction and phase.
- **Vetula** builds chord progressions and voicings (pitch content from
  [harmonia](https://github.com/afcondon/purescript-harmonia)).
- **Balistes** is a multilane drum machine: rhythms written step by step on
  the sixteen lanes of one kit, kept and played by name.
- **Conspicillum** is a grain machine whose scenes are written as one line.
- **Selene** makes many related signals from one source: LFOs, clocks,
  Euclids, envelopes, random sources and notes, laid across an ES-9 or an FH-2
  in a Eurorack case.
- **The Dashboard** is one page for the whole rig: which machines are open,
  play and stop for each, tempo and Link, and Panic.

Vetula and Odonus also run in the browser alone, with no rig, at
[trigger-fish.app](https://trigger-fish.app).

## How it fits together

Triggerfish is the face. The engines underneath are shared:

- [reef](https://github.com/afcondon/reef) holds the machine engines, written
  once in PureScript and compiled to both JavaScript (here) and Erlang.
- [Littorina](https://github.com/afcondon/littorina) is Tidal's pattern engine.
- [Architeuthis](https://github.com/afcondon/architeuthis) runs the same
  machines on the BEAM. With it running, Triggerfish keeps tempo over Ableton
  Link, plays MIDI to your synths and sends CV to the modular.
- [binnacle](https://github.com/afcondon/binnacle) gives the browser a
  Link-locked clock and a lookahead scheduler.

## Building

Needs PureScript (`purs` 0.15.x), spago 1.0 and Node 22; `nix develop
github:afcondon/quartermaster#purescript` gives all three. `spago.yaml` takes
sibling repositories by path (harmonia, reef, binnacle, amphora's `api/`,
helm, geode-web, Bosun's `protocol/`, Hawser and several Hylograph
libraries), so they must be checked out at the relative paths it names.
**[`install/`](install/README.md) does that**: clone this repository to
`<root>/music/live-coding/triggerfish`, then

```sh
install/clone.sh   # the sibling repositories, at commits known to build with this one
make               # build every page's bundle into public/
spago test
```

`install/manifest.tsv` lists every repository, the commit it is pinned to, and
whether Triggerfish alone needs it or only the Atlantis rig does
(Architeuthis, Diaphus, Limulus, and the Eurorack daemons).
`install/README.md` goes on to the rig.

Each page has its own bundle, so after changing shared code use `make`, or the
other pages go stale. Serve `public/` with geode-web's `web/` mounted at
`/geode/` on the same origin, where the pages load the Geode synths
(`install/rig.sh up` does this with static-httpd on `:3023`), and open a
machine's page (`odonus.html`, `vetula.html`, ...) or `dashboard.html`.

## Licence

MIT. Triggerfish does not compile in Littorina (Tidal's engine, GPL as Tidal
is): Tidal patterns are evaluated on the rig, by Architeuthis. Versions from
2026-10-08 until the change were GPL-3.0-or-later. See `LICENSE-NOTICE.md`.
