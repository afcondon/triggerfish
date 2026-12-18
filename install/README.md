# Installing Triggerfish

How to build Triggerfish from public sources on a new machine, and optionally
the Atlantis rig around it. Written for a person or for a Claude Code session
working for one: follow it in order, and when a step fails, report it (see
"Reporting") rather than working around it quietly.

| File | What it is |
|---|---|
| `manifest.tsv` | every repository, where it goes, the commit known to build with this Triggerfish, and its tier |
| `clone.sh` | clones the manifest around this checkout |
| `rig.sh` | `up` / `down` / `status` for whatever has been built |
| `probe.mjs` | sends one block to Architeuthis over its WebSocket and prints the reply |
| `pin.sh` | for the author: re-pins the manifest to the checkouts around this one |

## Two levels

**Triggerfish alone** (tier `triggerfish`): the pages (Dashboard, Vetula,
Odonus, Balistes, Melichthys, Cenote, Conspicillum, Selene) built and served
on `http://localhost:3023`, playing the **Geode synths** in the browser (the
Mutable Instruments firmwares compiled to WebAssembly, from geode-web), or
Web MIDI to a synth of your own. Each page plays by itself (**Solo**, the
Dashboard's default). No engine, no Link, no hardware. This is what
`trigger-fish.app` serves, built locally.

**The Atlantis rig** (tier `atlantis`) adds the engine and its wires:
Architeuthis (TidalCycles on the BEAM, `:3012`), which schedules the machines
when the Dashboard is switched to **Atlantis**; Diaphus, the Ableton Link peer
and the MIDI output; and Limulus, a Tidal text editor (`:3036`). Amphora
(`:3024`), the store the Library drawers keep in, is cloned in either tier.

**The Eurorack side** (tier `modular`) adds es9-daemon (an Expert Sleepers
ES-9), fh2-config (an FH-2), and Itajara with Quadrat (the looper and
sampler). These need that hardware. **None of it has been installed from
these instructions on a machine other than the author's; treat it as
unverified.** Neither has SuperCollider/SuperDirt, which the author's rig
runs for samples (`audio/superdirt-core.sh`) and which is not covered here.

## Requirements

- **macOS** for the `atlantis` and `modular` tiers (Diaphus speaks CoreMIDI,
  es9-daemon CoreAudio). The `triggerfish` tier needs only the build tools
  and a browser, but has been built on macOS only.
- **Chrome** (or another Chromium) for the pages: the Geode synths run in an
  AudioWorklet, which needs `localhost` or https, and Web MIDI is Chromium's.
- **The toolchain.** Recommended: [Nix](https://nixos.org), and the author's
  public flake, which pins every tool:

  ```sh
  nix develop github:afcondon/quartermaster#purescript  # purs, spago, node 22, esbuild
  nix develop github:afcondon/quartermaster#go          # go (the page server)
  nix develop github:afcondon/quartermaster#purerl      # adds erlang 28, rebar3 (Architeuthis)
  nix develop github:afcondon/quartermaster#rust        # rustc, cargo, cmake (Diaphus, es9-daemon)
  ```

  Run each build step inside the shell named for it (`nix develop <shell>
  --command <cmd>` runs one command). Without Nix, install: `purs` 0.15.x
  (0.15.17 is what the flake gives today), spago 1.0.x, Node 22, esbuild, Go
  1.22+, and for the rig Erlang/OTP 28, rebar3, stable Rust and cmake.
  Installing Nix needs a real terminal and `sudo`, so it is a step for the
  person, not for Claude.

## 1. Clone

The repositories find each other by **relative path**, so they must sit at
the layout `manifest.tsv` gives, under one root. Clone Triggerfish to
`<root>/music/live-coding/triggerfish` and let `clone.sh` place the rest:

```sh
git clone https://github.com/afcondon/triggerfish ~/atlantis/music/live-coding/triggerfish
cd ~/atlantis/music/live-coding/triggerfish
install/clone.sh                    # tier triggerfish, at the pinned commits
install/clone.sh --tier atlantis    # or: also the engine, Link and MIDI out
```

It clones over https with plain `git` and checks out the commit each
repository is pinned to, the set known to build with this Triggerfish. An
existing checkout is left alone (`--update` moves it; `--latest` takes each
repository's `main` instead of its pin). The rest of this file calls
`~/atlantis` the root.

## 2. Build Triggerfish (tier `triggerfish`)

```sh
cd ~/atlantis/music/live-coding/triggerfish
make                                # purescript shell
```

Check: the last lines are `✓ 8 bundles fresh` and `✓ stamped 8 page(s)`.
spago fetches the registry packages on the first build. Anything else, such
as `Could not resolve "<package>"`, is a report.

The page server (go shell):

```sh
cd ~/atlantis/static-httpd && go build -o static-httpd .
```

Optional, so the Library drawers are kept outside the browser (purescript
shell):

```sh
cd ~/atlantis/music/live-coding/amphora && npm install && spago build
```

`npm install` downloads DuckDB's prebuilt driver; if that download fails it
quietly compiles DuckDB from source instead, which takes a long time and a
lot of memory. If it sits compiling, interrupt it and run it again.
Check: `output/Amphora.Main/index.js` exists. Its database is
`~/atlantis/amphora.duckdb`, made on first start.

## 3. Build the rig (tier `atlantis`)

Architeuthis (purerl shell):

```sh
cd ~/atlantis/music/live-coding/architeuthis
npm install          # purs-backend-erl, the PureScript → Erlang backend
make deps            # rebar3: cowboy, ranch, jsx
make                 # spago build (PureScript → Erlang), then erlc → ebin/
```

Check: `ebin/main@ps.beam` exists. `make` prints compiler warnings, which
are expected, and **does not stop on an erlc error**, so read its output for
lines with `: error`.

Diaphus (rust shell): `cd ~/atlantis/music/diaphus && cargo build --release`;
check `target/release/diaphus` exists.

Limulus (optional): `cd ~/atlantis/music/live-coding/limulus && npm install`.
Its page bundle is committed. Without more, it talks to Architeuthis only;
running Haskell Tidal beside it is described in Limulus's own README.

### MIDI out: the `IAC Driver Tidal` bus (a step for the person)

In Atlantis, sound leaves as MIDI on a virtual bus that must be named
exactly `Tidal`: open **Audio MIDI Setup** → Window → **Show MIDI Studio**,
double-click **IAC Driver**, tick **Device is online**, rename its port to
**`Tidal`**, then quit Chrome completely and reopen it (a running Chrome
keeps the old port name). Something must listen on that bus and play: a DAW
or a soft synth (GarageBand is free). With nothing listening, everything works
and is silent.

## 4. Run

```sh
cd ~/atlantis/music/live-coding/triggerfish
install/rig.sh up        # starts whatever has been built
install/rig.sh status
```

Logs are in `~/atlantis/logs/`. Open
`http://localhost:3023/dashboard.html`, then a machine: `vetula.html`,
`odonus.html`. `install/rig.sh down` stops everything it started.

## 5. Check

- **Triggerfish alone:** on Vetula, choose a Geode synth (or Vetula's
  browser piano) as the sound and click a chord: it should sound. On Odonus,
  press Play. Expected and not a fault: the Dashboard's rig panels read the
  engine, Bosun and the rig checks as out of reach, and its links to Quadrat
  and Limulus fail, because they are not running.
- **The rig:** `node install/probe.mjs` sends `hush` and should print a line
  starting `OK`; `curl -s localhost:3024/health` should print `ok`. Choose
  **Atlantis** on the Dashboard; Odonus shows an Atlantis tag; press Play: the
  notes now come from the rig, over the IAC bus. Silent? Look in
  `~/atlantis/logs/diaphus.log` for `unknown destination`.
- In Atlantis the rig holds what it plays, so closing a page does not stop
  it: use the page's ■ Stop or PANIC, or `node install/probe.mjs` (`hush`).

## Reporting

File one issue per problem at
[afcondon/triggerfish](https://github.com/afcondon/triggerfish/issues), with
the step, the exact command and its exact output (trimmed, never
paraphrased), the machine (`sw_vers`, `uname -m`), the toolchain route (Nix
or not, with `purs --version`, `node --version`, `erl -version`), and
`git -C <root>/<path> rev-parse --short HEAD` for the repository involved.
Say what you changed to get past it, if anything. A clean install deserves
an issue too, titled "Installed OK".
