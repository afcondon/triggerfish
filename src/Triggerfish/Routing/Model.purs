-- | `Triggerfish.Routing.Model` — the unified routing table: which sources fan
-- | out to which destinations, on what device, with what offset.
-- |
-- | The model, and the whole point of the module:
-- |
-- |   **a source fans out to a SET of destinations, and a destination's shape
-- |   depends on its device.**
-- |
-- | See `docs/DESIGN-routing.md`. Everything here is placement — rig-facing fact
-- | about where sound comes out — and deliberately NOT part of any machine's
-- | musical model. `Reef.Odonus.Head` and the Balistes brains co-simulate with the
-- | BEAM and carry musical facts only; a saved pattern must not drag a patch
-- | cable along with it.
-- |
-- | ## Why one table rather than per-machine constants
-- |
-- | Before this, placement lived in: `Odonus.Grid`'s `midiPortName`/`envPortName`,
-- | `Balistes.Types.drumChannel`, `Midi.Routing`'s three `*Channel` functions, the
-- | shell's `routing`/`audition` maps, Selene's doc text, and a hardcoded `KIT`
-- | table in *another repo* (`fh2-config/scripts/apply-drum-breakout.mjs`). Each
-- | was locally sensible; together they meant no surface could answer "where does
-- | this go", and two of them were already wrong in ways nothing could see.
-- |
-- | ## Granularity: this table is per-JACK, Selene's targets are per-BLOCK
-- |
-- | `Triggerfish.Rig.Target` is block-granular — `FH2 0` is a bank of eight, and
-- | that is right for Selene, whose polysignals fill a whole 8-wide block at once.
-- | A drum lane wants ONE gate and an Odonus head wants ONE envelope, so the
-- | destinations here address individual jacks. The two coexist rather than one
-- | replacing the other: a Selene block claim and a drum's jack claim contend for
-- | the same hardware.
module Triggerfish.Routing.Model
  ( Source(..)
  , sourceLabel
  , sourceKey
  , Destination(..)
  , InstrumentId(..)
  , instrumentLabel
  , polyJacks
  , es9JackBus
  , es9JackVco
  , destLabel
  , Leg
  , newLeg
  , drumPad
  , padsLabel
  , legWire
  , Route
  , Table
  , defaultTable
  , defaultTableFor
  , rigTableFor
  , defaultPort
  , healPorts
  , legsFor
  , liveLegsFor
  , setLegs
  , fallsBackFor
  , setFallsBack
  , reachesInSolo
  , fallsToBrowser
  , cardSource
  , cardChannelOf
  , cardLegs
  , seedCards
  , modifyLeg
  , removeLeg
  , addLeg
  , setDestField
  , Reach(..)
  , Ports
  , reachOf
  , reachNote
  , unreachable
  , Wire
  , RampleWire
  , wireOf
  , isInterface
  , carriesLine
  , fh2Port
  , fh2GateChannel
  , fh2VoiceChannel
  ) where

import Prelude


import Control.Alt ((<|>))
import Data.Array (any, filter, find, findIndex, foldl, head, length, mapMaybe, mapWithIndex, snoc, updateAt, (!!))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Tuple (Tuple(..), snd)
import Data.String (Pattern(..), contains, stripPrefix)
import Data.String.Common (joinWith)
import Reef.Vetula.VoiceName (voiceCount, voiceLetter)


-- ---------------------------------------------------------------------------
-- Sources
-- ---------------------------------------------------------------------------

-- | What is emitting. One constructor per thing a player would think of as
-- | "a voice you could point somewhere".
-- |
-- | `SDrumLane` is indexed by `Balistes.Pattern.canonKit` position, NOT by brain.
-- | All three brains (Grids, Rytm, the Tidal rack) are already laid against that
-- | same 16-lane kit, so routing is a property of the LANE and survives a brain
-- | switch — which is what you want, since the patch cable didn't move when you
-- | changed how the kick is being decided. It also means Grids' three lanes are
-- | not a different case: it simply lights three of the sixteen rows.
data Source
  = SOdonusHead Int      -- 0..3
  | SDrumLane Int        -- canonKit index 0..15
  | SVetulaVoice String  -- "" = the default (unnamed) voice
  | SSeleneBank String   -- a Selene destination, by its stable alias

derive instance eqSource :: Eq Source

sourceLabel :: Source -> String
sourceLabel = case _ of
  SOdonusHead h -> "Odonus " <> fromMaybe (show (h + 1)) (romans !! h)
  SDrumLane i -> "Drums " <> show i
  SVetulaVoice "" -> "Vetula (default)"
  -- channels 1 to 8 are the voices P to W: named as Vetula names them
  SVetulaVoice nm | Just ch <- stripPrefix (Pattern "ch") nm -> case Int.fromString ch of
    Just n | n >= 1 && n <= voiceCount -> "Vetula " <> voiceLetter n
    _ -> "Vetula ch " <> ch
  SVetulaVoice nm -> "Vetula · " <> nm
  SSeleneBank a -> "Selene · " <> a
  where
  romans = [ "I", "II", "III", "IV" ]

-- | A stable string key. Used by the store, so its spelling is a wire format:
-- | changing one orphans that row's saved routing (harmless — it falls back to
-- | the default — but it silently loses a user's edit, so don't).
sourceKey :: Source -> String
sourceKey = case _ of
  SOdonusHead h -> "odonus.head." <> show h
  SDrumLane i -> "drums.lane." <> show i
  SVetulaVoice nm -> "vetula.voice." <> nm
  SSeleneBank a -> "selene.bank." <> a

-- ---------------------------------------------------------------------------
-- Destinations
-- ---------------------------------------------------------------------------

-- | Where a source's output goes. The shape differs per device because the
-- | devices genuinely differ — flattening these into "a channel number" is what
-- | made the FH-2 envelope bug possible (same channel NUMBER, different device,
-- | completely different meaning).
data Destination
  -- | A MIDI note on a port, canonical channel 1..16. `port` is a substring
  -- | matched against WebMIDI's port names, as `Binnacle.Midi.findOutput` does.
  = DMidi { port :: String, channel :: Int }
  -- | An FH-2 polyenv envelope, 1..8. Addressed by MIDI channel on the FH-2's own
  -- | port — envelope N listens on channel N — so firing it is sending the note
  -- | there. The channel is NOT free: polyenv owns 1..8 by construction, which is
  -- | why this is its own constructor rather than a `DMidi` with a channel.
  | DFh2Env { slot :: Int }
  -- | An FH-2 note-filtered trigger MCV driving one FHX-8GT jack. `note` is a
  -- | SELECTOR the MCV matches on, not a pitch; `jack` is where the gate appears.
  -- | The two are only correct relative to each other, which is the argument for
  -- | one table owning both.
  | DFh2Gate { note :: Int, jack :: Int }
  -- | An FH-2 VOICE, by the MIDI channel that plays it: notes on the FH-2's
  -- | port. Which jacks it comes out of (its pitch, its envelope, its gate on
  -- | the FHX-8GT) is a Selene voice layout's business, a POLYVOICE on the
  -- | Selene page (docs/kb/plans/selene-voice-layouts.md); the table only plays.
  -- | It was a pitch jack with the gate on the next one, which the rig built
  -- | from `routing/fh2-voices`; a stored jack reads as its channel.
  | DFh2Voice { channel :: Int }
  -- | An ES-9 gate, on gate block `block` (0-based), jack 1..8.
  | DEs9Gate { block :: Int, jack :: Int }
  -- | A MONO PITCH LINE on the ES-9: pitch on panel jack `jack` (1-8), and a
  -- | gate on panel jack `gate` (1-8; 0 = no gate). Panel jacks rather than
  -- | es9-daemon buses, because that is how a cable is patched and because the
  -- | two numberings are offset (bus = jack + 7, `es9JackBus`). A glide cell
  -- | holds the gate and slides the pitch into the next note: the acid slide
  -- | (`Reef.Articulation`, played by the rig).
  | DEs9Cv { jack :: Int, gate :: Int }
  -- | The `continuo` MIDI port, kept separate from `DMidi` because it is a fixed
  -- | rig fixture rather than a port you pick.
  | DContinuo { channel :: Int }
  -- | A Squarp Rample voice playing a SLICED card, where a pitch is not a note.
  -- |
  -- | Every other MIDI destination here sends the pitch it is handed. This one
  -- | cannot. A note reaching a Rample selects a voice and a layer, never a
  -- | pitch, so a melody sent to it as notes arrives as rhythm with the tune
  -- | thrown away. Pitch on this module is the START POINT — which slice of a
  -- | concatenated sample to play — so one event becomes two messages in a
  -- | fixed order: `CC(voice * 10 + 4)` naming the slice, then the trigger note
  -- | `settleMs` later. That order is load-bearing. A trigger arriving first
  -- | plays the PREVIOUS slice, which sounds like a wrong note rather than like
  -- | a fault, and so is the kind of bug you chase in the music instead of in
  -- | the code.
  -- |
  -- | `slots` and `pitchOfSlot0` are facts about the CARD, not about the
  -- | module: they come from the `_msm/index.json` that `msm kit build` writes
  -- | when it compiles one. The defaults describe the piano at bank P0
  -- | (SLICER /64, slice 0 = C2 = 36).
  -- |
  -- | Four voices are four legs on ONE port and ONE channel differing only in
  -- | `voice` — NOT four channels, which is the natural guess and is wrong.
  | DRample
      { port :: String
      , channel :: Int
      , voice :: Int           -- 1..4
      , trigger :: Int         -- the SP note that fires this voice
      , slots :: Int           -- the card's SLICER division
      , pitchOfSlot0 :: Int    -- MIDI note of slice 0
      , settleMs :: Int        -- how far AHEAD of the note the CC must land
      }
  -- | The WHOLE Rample as one polyphonic instrument, its four voices allocated
  -- | at play time.
  -- |
  -- | `DRample` names a wire — this note always fires that voice. This cannot be
  -- | said that way, for the same reason `DPoly` cannot: which voice sounds a
  -- | note depends on which are already ringing. A Rample voice is monophonic
  -- | and a struck slice rings until something takes the voice back, so ONE
  -- | voice playing a sustaining instrument cuts every note with the next.
  -- | Four interchangeable voices ARE the polyphony.
  -- |
  -- | `Reef.Voices.rample` holds the decision (round-robin, steal the
  -- | longest-idle, leave holes) and its measured 40 ms settle; the triggers are
  -- | the card's `SETTINGS > SPx` notes in voice order.
  | DRamplePoly
      { port :: String
      , channel :: Int
      , triggers :: Array Int   -- SPx note per voice, voice order
      , slots :: Int
      , pitchOfSlot0 :: Int
      }
  -- | A POLYPHONIC INSTRUMENT, whose voices are allocated at play time.
  -- |
  -- | Every other constructor here names a WIRE — this note always goes to that
  -- | channel, that bus, that jack. A shared-output instrument cannot be said
  -- | that way: on a Saïch, which of four oscillators sounds a note depends on
  -- | which are already busy, so the destination is the instrument and the
  -- | allocator picks the wire. `Reef.Voices` holds that decision; the jacks it
  -- | picks between are `polyJacks`.
  -- |
  -- | `DEs9Cv` is the degenerate case of this — a one-voice instrument with no
  -- | way to silence itself is exactly a plain CV bus — and the two are worth
  -- | collapsing eventually, but not in the change that introduces this one.
  | DPoly { inst :: InstrumentId, sortByPitch :: Boolean }
  -- | A SAMPLE, played by SuperDirt on the rig: sample `n` of the Quadrat set
  -- | `set` (a set's directory is a SuperDirt bank), its splice window as
  -- | percentages, reverse, gain in percent, and `chop`, which plays the window
  -- | as that many slices across the step. Rig mode only: a browser cannot send
  -- | OSC, so in Local mode the lane plays its other legs and not this one.
  -- | Integers throughout, because the editor and the store deal in them.
  | DSample
      { set :: String
      , n :: Int
      , begin :: Int
      , end :: Int
      , reverse :: Boolean
      , gain :: Int
      , chop :: Int
      }
  -- | A GEODE FIRMWARE in this browser: a Mutable Instruments alt firmware,
  -- | compiled to WASM and run in an AudioWorklet (`Triggerfish.Geode`). Played
  -- | by the page itself, so it needs no port and no rig, and in Atlantis mode
  -- | the page still plays it while the BEAM plays everything else. It names a
  -- | SYNTH (`Triggerfish.Geode.Synth`), not a firmware, so two synths can run
  -- | one firmware with different patches; the default synths are named for
  -- | their firmwares, so a leg saved as `geode:obsidian` means what it did.
  | DGeode { synth :: String }

derive instance eqDestination :: Eq Destination

-- | A polyphonic instrument the rig knows how to drive. An ADT rather than a
-- | string so a typo is a build error instead of a route that silently never
-- | sounds.
data InstrumentId = Saich | Rings

derive instance eqInstrumentId :: Eq InstrumentId

instrumentLabel :: InstrumentId -> String
instrumentLabel = case _ of
  Saich -> "Saïch"
  Rings -> "Rings"

-- | Which es9-daemon buses an instrument occupies: one per voice it exposes,
-- | plus the single control jack that makes a note audible.
-- |
-- | Both shapes here are "n pitch jacks and one control jack", but the control
-- | jack means opposite things — the Saïch's says how many voices reach the
-- | output, Rings' says take the pitch on the bus NOW — so `ctrlLabel` carries
-- | which, for anything that has to name it.
-- |
-- | Lives here rather than beside the driving code because it is ROUTING — what
-- | is patched where.
polyJacks :: InstrumentId -> { voiceBuses :: Array Int, ctrlBus :: Int, ctrlLabel :: String }
polyJacks = case _ of
  -- Patched 2026-08-11: voices on ES-9 panel jacks 1-4, mix CV on jack 5.
  -- es9-daemon bus = panel jack + 7.
  Saich -> { voiceBuses: [ 8, 9, 10, 11 ], ctrlBus: 12, ctrlLabel: "mix" }
  -- Rings allocates internally, so however many voices it holds it presents ONE
  -- pitch input — panel jack 6 — and one STRUM, jack 7.
  Rings -> { voiceBuses: [ 13 ], ctrlBus: 14, ctrlLabel: "strum" }

destLabel :: Destination -> String
destLabel = case _ of
  DMidi d -> d.port <> " ch " <> show d.channel
  DFh2Env d -> "FH-2 envelope " <> show d.slot
  DFh2Gate d -> "FH-2 gate → FHX-8GT jack " <> show d.jack <> " (note " <> show d.note <> ")"
  DFh2Voice d -> "FH-2 voice on ch " <> show d.channel <> " (its jacks are the Selene POLYVOICE's)"
  DEs9Gate d -> "ES-9 GT " <> show d.block <> " jack " <> show d.jack
  DEs9Cv d -> "ES-9 pitch jack " <> show d.jack <> (if d.gate > 0 then ", gate jack " <> show d.gate else "")
  DPoly d ->
    let js = polyJacks d.inst
    in instrumentLabel d.inst
         <> (if d.sortByPitch then " · lowest note on voice 1" else "")
         <> " (" <> show (length js.voiceBuses)
         <> " voices, ES-9 buses " <> joinWith "/" (map show js.voiceBuses)
         <> ", " <> js.ctrlLabel <> " " <> show js.ctrlBus <> ")"
  DContinuo d -> "continuo ch " <> show d.channel
  DRample d ->
    d.port <> " ch " <> show d.channel <> " · Rample voice " <> show d.voice
      <> " (note " <> show d.trigger <> ", slice of " <> show d.slots
      <> " from " <> show d.pitchOfSlot0 <> ", CC " <> show (d.voice * 10 + 4)
      <> " " <> show d.settleMs <> "ms early)"
  DSample d ->
    "SuperDirt " <> d.set <> ":" <> show d.n <> " " <> show d.begin <> "–" <> show d.end <> "%"
      <> (if d.reverse then " reversed" else "")
      <> (if d.chop > 1 then " chop " <> show d.chop else "")
      <> " gain " <> show d.gain <> "% (Rig mode)"
  DGeode d -> d.synth <> " (Geode synth, in this browser)"
  DRamplePoly d ->
    d.port <> " ch " <> show d.channel <> " · Rample, 4 voices allocated"
      <> " (notes " <> joinWith "/" (map show d.triggers)
      <> ", slice of " <> show d.slots <> " from " <> show d.pitchOfSlot0 <> ")"

-- ---------------------------------------------------------------------------
-- The table
-- ---------------------------------------------------------------------------

-- | One leg of a fan-out.
-- |
-- | `offsetMs` exists because **doubling is the point and doubling flams.** The
-- | paths are not the same length — an FH-2 gate goes browser → WebMIDI → FH-2,
-- | an ES-9 gate goes browser → rig WS → es9-daemon → CoreAudio buffer, and
-- | Ableton adds its own input buffer on top. Two kicks 5 ms apart is an audible
-- | flam, so a doubled kick with no per-leg trim works perfectly and sounds
-- | wrong — the worst available outcome, because the player blames the drums.
-- | Defaults to 0.0; DeepStar's calibration tables are where real defaults should
-- | come from once this is wired to them.
-- |
-- | `on` mutes a leg without deleting it, because trying the double and backing
-- | it out is the actual gesture. A muted leg keeps its offset and its place.
-- |
-- | `note` is the note a drum lane's MIDI leg sends, or −1 for the hit's own
-- | (the lane's GM note). A rhythm names no notes (2026-10-13): which note an
-- | instrument hears is set here, where the hit leaves — by default a Drum
-- | Rack's pads, so lane n plays pad n (`drumPad`).
type Leg =
  { dest :: Destination
  , offsetMs :: Number
  , on :: Boolean
  , note :: Int
  }

-- | Lane `i`'s pad on an Ableton Drum Rack (or any 16-pad kit from C1): 36,
-- | 37, … so lane 1 is pad 1.
drumPad :: Int -> Int
drumPad i = 36 + i

-- | What a run of pads is called where a player sets them.
padsLabel :: String
padsLabel = "Drum Rack pads (lane n → pad n, 36–51)"

-- | A new leg to `d` for this source: a drum lane's MIDI or continuo leg
-- | plays its pad; everything else sends the note it is given.
newLeg :: Source -> Destination -> Leg
newLeg src d = { dest: d, offsetMs: 0.0, on: true, note }
  where
  note = case src, d of
    SDrumLane i, DMidi _ -> drumPad i
    SDrumLane i, DContinuo _ -> drumPad i
    _, _ -> -1

-- | The wire a leg sends down: its destination's, with the leg's own note
-- | where it sets one. Every emit path and the monitor read a leg through
-- | this, so a note set in the matrix is the note that goes out, in the
-- | browser and on the rig alike.
legWire :: Leg -> Maybe Wire
legWire leg = wireOf leg.dest <#> \w ->
  if leg.note >= 0 && plain leg.dest then w { noteOverride = Just leg.note } else w
  where
  plain = case _ of
    DMidi _ -> true
    DContinuo _ -> true
    _ -> false

-- | `fallsBack`: whether the source, when none of its legs reaches anything a
-- | page can play in Solo, sounds in the browser's own voice rather than not at
-- | all (AC, 2026-10-27). On by default; turned off per source in the matrix's
-- | browser-voice column, where the fallback is shown (AC, 2026-12-11: it had
-- | been invisible, so it read as a route that could not be cancelled).
type Route = { source :: Source, legs :: Array Leg, fallsBack :: Boolean }

type Table = Array Route

-- | The MIDI port a default table sends to, given the ports that exist: the IAC
-- | bus if there is one (the rig's Ableton template listens there), otherwise
-- | the first output. `""` when none are known yet, which port matching reads
-- | as "the first output there is" (a name matches by substring).
-- |
-- | Not "IAC" by fiat: on a machine without it switched on, or on Windows, a
-- | default that names IAC reaches nothing. See `docs/kb/plans/dashboard.md`,
-- | "Zero install".
defaultPort :: Array String -> String
defaultPort ports = fromMaybe "" (find (contains (Pattern "IAC")) ports <|> head ports)

-- | The table with each leg on an IAC bus that is gone moved to the IAC bus
-- | there is, when there is exactly one. A browser running since before the
-- | bus was made or renamed hands the page the old name, the page saves it,
-- | and from then on every note in Atlantis goes to a port CoreMIDI does not
-- | have (installing-triggerfish#10). A port a leg names that still exists,
-- | or any other missing port, is left as it is: the matrix shows that as
-- | "not on this computer".
healPorts :: Array String -> Table -> Table
healPorts ports = map \r -> r { legs = map (\l -> l { dest = heal l.dest }) r.legs }
  where
  iacs = filter (contains (Pattern "IAC")) ports
  gone p = p /= "" && contains (Pattern "IAC") p && not (any (contains (Pattern p)) ports)
  heal d = case iacs of
    [ only ] -> case d of
      DMidi x | gone x.port -> DMidi x { port = only }
      DRample x | gone x.port -> DRample x { port = only }
      DRamplePoly x | gone x.port -> DRamplePoly x { port = only }
      _ -> d
    _ -> d

-- | The default table before any port is known: every MIDI leg on `""`, the
-- | first output. A page replaces it with `defaultTableFor` its ports, once, at
-- | first run, and saves that, so the choice is made once and shown.
defaultTable :: Table
defaultTable = defaultTableFor []

-- | The table a browser starts with (AC, 2026-12-14): each machine plays its
-- | own synth in the page (`Geode.Instruments`), so Solo sounds with nothing
-- | routed by hand. Odonus's heads play the `odonus` synth, a part each, and
-- | Balistes' lanes the `balistes` kit, by their GM notes. Vetula's rows keep
-- | the rig's channels: its page plays its own voice in Solo, not the table.
-- |
-- | The rig's table, MIDI to Ableton and the FH-2's envelopes and gates, is
-- | `rigTableFor`.
defaultTableFor :: Array String -> Table
defaultTableFor ports = map own (rigTableFor ports)
  where
  own r = case r.source of
    SOdonusHead _ -> r { legs = [ geodeLeg r.source "odonus" ] }
    SDrumLane _ -> r { legs = [ geodeLeg r.source "balistes" ] }
    _ -> r
  geodeLeg src synth = newLeg src (DGeode { synth })

-- | The rig's table == the standard Ableton project template, plus the FH-2
-- | envelope and drum-gate bindings the rig is actually patched for, with its
-- | MIDI legs on `defaultPort` of these ports.
-- |
-- | Odonus heads: note to the MIDI port on channels 1..4, envelope N to the
-- | FH-2. This is what shipped on 2026-08-08 as hardcoded constants; it is data
-- | now.
-- |
-- | Drum lanes: all sixteen to channel 10 on the MIDI port, lane n on pad n of
-- | a Drum Rack (`drumPad`; GM notes until 2026-10-13). The first four ALSO drive FHX-8GT jacks 5..8, which
-- | reproduces `apply-drum-breakout.mjs`'s `KIT` table — the same four rows, now
-- | somewhere a player can change them.
rigTableFor :: Array String -> Table
rigTableFor ports =
  odonus <> drums <> [ { source: SVetulaVoice "", legs: [ midiLeg iac 5 ], fallsBack: true } ]
  where
  iac = defaultPort ports
  midiLeg port ch = { dest: DMidi { port, channel: ch }, offsetMs: 0.0, on: true, note: -1 }
  envLeg slot = { dest: DFh2Env { slot }, offsetMs: 0.0, on: true, note: -1 }
  gateLeg note jack = { dest: DFh2Gate { note, jack }, offsetMs: 0.0, on: true, note: -1 }
  odonus =
    map (\h -> { source: SOdonusHead h, legs: [ midiLeg iac (h + 1), envLeg (h + 1) ], fallsBack: true })
      [ 0, 1, 2, 3 ]
  -- canonKit order: BD SD CP RS CH PH OH LT MT HT RD RB CR CW TB SH.
  -- The breakout script's four: BD→5, SD→6, CP→7, HH(CH)→8 (GT 1-4 are left
  -- for Selene voice layouts' gates).
  kitNotes = [ 36, 38, 39, 37, 42, 44, 46, 41, 47, 50, 51, 53, 49, 56, 54, 70 ]
  gateOf i = case i of
    0 -> [ gateLeg 36 5 ]
    1 -> [ gateLeg 38 6 ]
    2 -> [ gateLeg 39 7 ]
    4 -> [ gateLeg 42 8 ]
    _ -> []
  drums =
    mapWithIndex (\i _ -> { source: SDrumLane i, legs: [ newLeg (SDrumLane i) (DMidi { port: iac, channel: 10 }) ] <> gateOf i, fallsBack: true })
      kitNotes

-- | Every leg declared for a source, muted ones included (the editor wants those).
legsFor :: Table -> Source -> Array Leg
legsFor tbl src = maybe [] _.legs (find (\r -> r.source == src) tbl)

-- | Only the legs that should actually emit. This is what an emit path calls, so
-- | that "muted" is honoured in exactly one place.
liveLegsFor :: Table -> Source -> Array Leg
liveLegsFor tbl src = filter _.on (legsFor tbl src)

-- | Replace one source's legs, appending the row if it isn't in the table yet —
-- | so a Vetula voice or Selene bank that appears at runtime can be routed
-- | without the table having to have predicted it.
setLegs :: Source -> Array Leg -> Table -> Table
setLegs src legs tbl = case findIndex (\r -> r.source == src) tbl of
  Just i -> mapWithIndex (\j r -> if j == i then r { legs = legs } else r) tbl
  Nothing -> snoc tbl { source: src, legs, fallsBack: true }

-- | Whether a source falls back to the browser voice when nothing else reaches.
fallsBackFor :: Table -> Source -> Boolean
fallsBackFor tbl src = maybe true _.fallsBack (find (\r -> r.source == src) tbl)

setFallsBack :: Source -> Boolean -> Table -> Table
setFallsBack src on tbl = case findIndex (\r -> r.source == src) tbl of
  Just i -> mapWithIndex (\j r -> if j == i then r { fallsBack = on } else r) tbl
  Nothing -> snoc tbl { source: src, legs: [], fallsBack: on }

-- | Whether a leg reaches something a page plays in Solo: never an interface,
-- | which only the rig sends to; a port that is here; a Geode firmware, which
-- | the page plays itself.
reachesInSolo :: Array String -> Leg -> Boolean
reachesInSolo ports leg =
  leg.on && not (isInterface leg.dest) && reachOf { found: ports, rigUp: false } leg.dest == Reachable

-- | Whether a source plays the browser voice in Solo: none of its live legs
-- | reaches anything, and it has not been told to keep silent. The ONE rule:
-- | the page that plays and the matrix that shows it both ask this.
fallsToBrowser :: Array String -> Table -> Source -> Boolean
fallsToBrowser ports tbl src =
  fallsBackFor tbl src && not (any (reachesInSolo ports) (legsFor tbl src))

-- | A Vetula card's row. A card's address is its channel (`ch3` in its line),
-- | so the row is keyed by it: `vetula.voice.ch3` in the store.
cardSource :: Int -> Source
cardSource ch = SVetulaVoice ("ch" <> show ch)

cardChannelOf :: Source -> Maybe Int
cardChannelOf = case _ of
  SVetulaVoice nm -> stripPrefix (Pattern "ch") nm >>= Int.fromString
  _ -> Nothing

-- | Where a card's notes go: its row, or, with none, its own channel on the
-- | default port, which is what a card played before cards were routed.
cardLegs :: Array String -> Table -> Int -> Array Leg
cardLegs ports tbl ch = case find (\r -> r.source == cardSource ch) tbl of
  Just r -> r.legs
  Nothing -> cardDefault ports ch

cardDefault :: Array String -> Int -> Array Leg
cardDefault ports ch = [ newLeg (cardSource ch) (DMidi { port: defaultPort ports, channel: ch }) ]

-- | Give each card channel without a row its default row, so the matrix edits
-- | a row that already says where the card plays.
seedCards :: Array String -> Array Int -> Table -> Table
seedCards ports chs tbl = foldl seed tbl chs
  where
  seed t ch = if isJust (find (\r -> r.source == cardSource ch) t) then t else setLegs (cardSource ch) (cardDefault ports ch) t

-- | Edit one leg in place. Out-of-range index is a no-op rather than an error:
-- | the editor and the table can race a render, and dropping a stale click is
-- | better than throwing under the player.
modifyLeg :: Source -> Int -> (Leg -> Leg) -> Table -> Table
modifyLeg src i f tbl = setLegs src (mapWithIndex (\j l -> if j == i then f l else l) (legsFor tbl src)) tbl

removeLeg :: Source -> Int -> Table -> Table
removeLeg src i tbl = setLegs src (mapWithIndex Tuple (legsFor tbl src) # filter (\(Tuple j _) -> j /= i) # map snd) tbl

addLeg :: Source -> Destination -> Table -> Table
addLeg src d tbl = setLegs src (snoc (legsFor tbl src) (newLeg src d)) tbl

-- | Set one numeric field of a destination, by name, clamped to what the hardware
-- | actually has. Clamping here rather than in the UI means a typed value can
-- | never address a jack that isn't there — the editor is a wire like any other.
setDestField :: String -> Int -> Destination -> Destination
setDestField field v = case _ of
  DMidi d -> case field of
    "channel" -> DMidi d { channel = clamp 1 16 v }
    _ -> DMidi d
  DFh2Env d -> case field of
    "slot" -> DFh2Env d { slot = clamp 1 8 v }
    _ -> DFh2Env d
  DFh2Gate d -> case field of
    "note" -> DFh2Gate d { note = clamp 0 127 v }
    "jack" -> DFh2Gate d { jack = clamp 1 8 v }
    _ -> DFh2Gate d
  -- a voice is named by its MIDI channel
  DFh2Voice d -> case field of
    "channel" -> DFh2Voice d { channel = clamp 1 16 v }
    _ -> DFh2Voice d
  DEs9Gate d -> case field of
    "block" -> DEs9Gate d { block = clamp 0 7 v }
    "jack" -> DEs9Gate d { jack = clamp 1 8 v }
    _ -> DEs9Gate d
  DEs9Cv d -> case field of
    "jack" -> DEs9Cv d { jack = clamp 1 8 v }
    "gate" -> DEs9Cv d { gate = clamp 0 8 v }
    _ -> DEs9Cv d
  DContinuo d -> case field of
    "channel" -> DContinuo d { channel = clamp 1 16 v }
    _ -> DContinuo d
  DRample d -> case field of
    "channel" -> DRample d { channel = clamp 1 16 v }
    "voice" -> DRample d { voice = clamp 1 4 v }
    "trigger" -> DRample d { trigger = clamp 0 127 v }
    "slots" -> DRample d { slots = clamp 1 128 v }
    "pitchOfSlot0" -> DRample d { pitchOfSlot0 = clamp 0 127 v }
    "settleMs" -> DRample d { settleMs = clamp 0 500 v }
    _ -> DRample d
  DRamplePoly d -> case field of
    "channel" -> DRamplePoly d { channel = clamp 1 16 v }
    "slots" -> DRamplePoly d { slots = clamp 1 128 v }
    "pitchOfSlot0" -> DRamplePoly d { pitchOfSlot0 = clamp 0 127 v }
    "trig1" -> setTrig 0
    "trig2" -> setTrig 1
    "trig3" -> setTrig 2
    "trig4" -> setTrig 3
    _ -> DRamplePoly d
    where
    setTrig i = DRamplePoly d { triggers = fromMaybe d.triggers (updateAt i (clamp 0 127 v) d.triggers) }
  -- A polyphonic instrument has no numeric field to nudge: WHICH jack a note
  -- reaches is the allocator's decision, and the set it chooses between is a
  -- property of how the module is patched, not of this route.
  DPoly d -> DPoly d
  -- The window keeps at least one percent, so it never plays nothing.
  DSample d -> case field of
    "n" -> DSample d { n = clamp 0 999 v }
    "begin" -> DSample d { begin = clamp 0 (d.end - 1) v }
    "end" -> DSample d { end = clamp (d.begin + 1) 100 v }
    "reverse" -> DSample d { reverse = v /= 0 }
    "gain" -> DSample d { gain = clamp 0 200 v }
    "chop" -> DSample d { chop = clamp 1 16 v }
    _ -> DSample d
  -- Nothing to nudge yet: the firmware's own panel is not in the table.
  DGeode d -> DGeode d

-- ---------------------------------------------------------------------------
-- Reachability — can this leg actually emit, right now?
-- ---------------------------------------------------------------------------

-- | Whether a destination is reachable from the browser as things stand.
-- |
-- | This exists because of the failure shape this rig keeps producing: something
-- | load-bearing is dead and every surface still reads OK. A leg that cannot emit
-- | must SAY so — `Midi.findOutput` returning `Nothing` otherwise just means
-- | silence, and silence is indistinguishable from a musical decision.
data Reach
  = Reachable
  | NoPort String   -- named port absent from WebMIDI
  | NeedsRig        -- only emittable through the rig WS (browsers can't send UDP)
  | NotBuilt        -- a destination the table can name that nothing sends to yet

derive instance eqReach :: Eq Reach

-- | What the caller knows about the world. Kept as plain data so `reachOf` stays
-- | pure and testable rather than reaching for `Effect`.
type Ports =
  { found :: Array String  -- WebMIDI output port names present
  , rigUp :: Boolean       -- the Binnacle socket is connected
  }

reachOf :: Ports -> Destination -> Reach
reachOf ports = case _ of
  DMidi d -> portReach d.port
  -- Both FH-2 kinds are emitted as MIDI notes on the FH-2's own port, so the
  -- port is what gates them. (Their CONFIG side — which jack an MCV drives, what
  -- shape an envelope has — is the daemon's, applied out of band.)
  DFh2Env _ -> portReach fh2Port
  DFh2Gate _ -> portReach fh2Port
  DFh2Voice _ -> portReach fh2Port
  -- The ES-9 CV/gate generators live in es9-daemon behind OSC over UDP, which a
  -- browser cannot speak, so these would have to go through the rig. But no
  -- code, browser or rig, sends a leg of either kind yet: they used to read
  -- Reachable whenever the rig was up, and a drum lane routed to an ES-9 gate
  -- stayed silent with the router saying all was well (2026-09-28).
  DEs9Gate _ -> NotBuilt
  -- Played by the rig (Reef.Articulation), as every interface is.
  DEs9Cv _ -> if ports.rigUp then Reachable else NeedsRig
  -- Played by the rig voice, so only through the rig.
  DSample _ -> if ports.rigUp then Reachable else NeedsRig
  -- The page plays it itself, in either mode.
  DGeode _ -> Reachable
  -- Played by the rig, its allocator in Reef.Articulation.
  DPoly _ -> if ports.rigUp then Reachable else NeedsRig
  DContinuo _ -> portReach "continuo"
  DRample d -> portReach d.port
  DRamplePoly d -> portReach d.port
  where
  -- Substring, matching `Binnacle.Midi.findOutput`'s `indexOf` semantics, so the
  -- router's idea of "found" cannot disagree with the emit path's.
  portReach p = if isJust (find (contains (Pattern p)) ports.found) then Reachable else NoPort p

-- | Every live leg of a source that cannot currently emit, with the reason.
-- |
-- | The one function every surface should ask before rendering a source as
-- | healthy. `Midi.findOutput` returning `Nothing` produces silence, and silence
-- | is indistinguishable from a musical decision — so "nothing came out" has to
-- | be derivable from state rather than inferred by the player.
unreachable :: Ports -> Table -> Source -> Array { dest :: Destination, why :: Reach }
unreachable ports tbl src =
  mapMaybe check (liveLegsFor tbl src)
  where
  check l = case reachOf ports l.dest of
    Reachable -> Nothing
    why -> Just { dest: l.dest, why }

reachNote :: Reach -> String
reachNote = case _ of
  Reachable -> ""
  NoPort p -> "no '" <> p <> "' port"
  NeedsRig -> "needs the rig"
  NotBuilt -> "nothing sends here yet"

-- ---------------------------------------------------------------------------
-- Lowering — every reachable destination is a note on a port
-- ---------------------------------------------------------------------------

-- | The FH-2's own USB MIDI port. Same needle fh2-config uses.
fh2Port :: String
fh2Port = "FH-2"

-- | The MIDI channel the FH-2's note-filtered trigger MCVs listen on. Mirrors
-- | `CH` in `fh2-config/scripts/apply-drum-breakout.mjs`, which is what actually
-- | configures them — so if that changes, this must, and the pair is worth
-- | keeping in view. (Once the router can push the MCV config itself, this
-- | becomes a field of `DFh2Gate` rather than a constant.)
fh2GateChannel :: Int
fh2GateChannel = 10

-- | The channel an FH-2 voice stored by its old pitch jack (1, 3, 5, 7) plays
-- | on: 11, 12, 13, 14, the channels a Selene voice layout starts from.
fh2VoiceChannel :: Int -> Int
fh2VoiceChannel jack = 10 + (jack + 1) / 2

-- | What an emit path actually needs: a port, a canonical channel, and possibly
-- | a note number that replaces the source's own.
-- |
-- | The unification worth noticing: **every destination reachable from the
-- | browser today is a MIDI note on some port.** An FH-2 envelope is a note on
-- | the FH-2 port at channel = slot; an FH-2 gate is a note on the FH-2 port at
-- | the MCV listen channel whose PITCH is the selector the MCV matches. So one
-- | emit primitive serves all of them, and Odonus and Balistes stop having
-- | separate output code.
-- |
-- | `Nothing` means "not emittable from the browser" — the ES-9 kinds, which live
-- | behind es9-daemon's OSC over UDP. Those are `NeedsRig` in `reachOf`, and a
-- | caller that silently skipped them without saying so would be reproducing the
-- | exact failure this module exists to prevent.
type Wire =
  { port :: String
  , channel :: Int          -- canonical 1..16
  , noteOverride :: Maybe Int
  -- `Just` only for a Rample, whose pitch does not travel in the note. Carried
  -- on the wire rather than handled by a separate emit path so that a Rample
  -- leg keeps every property of an ordinary one — per-leg offset, mute,
  -- reachability, fan-out — and no caller has to special-case it.
  , rample :: Maybe RampleWire
  }

-- | What a Rample needs in order to hear a pitch: the arithmetic lives in
-- | `Reef.Rample`, and these are its inputs. Same module the purerl-tidal sink
-- | calls, so the browser and the BEAM cannot drift about which slice a G4 is.
type RampleWire =
  { voice :: Int
  , trigger :: Int
  , slots :: Int
  , pitchOfSlot0 :: Int
  , settleMs :: Int
  }

-- | Whether this destination carries a musical LINE — something for which
-- | legato, portamento, ties and ratchets are meaningful — as opposed to a
-- | TRIGGER, which is fired once and has no pitch continuity to preserve.
-- |
-- | An FH-2 envelope or gate is a trigger: sliding into it means nothing, and
-- | retriggering it per ratchet would be a different musical decision from the
-- | one the player made in the note grid. A MIDI or continuo destination is a
-- | line. Odonus branches on this so its expressive logic runs where it applies
-- | and nowhere else.
-- | Whether a destination is a modular INTERFACE (the ES-9, the FH-2, or an
-- | instrument reached through them), which only the rig sends to: in Solo a
-- | page plays Web MIDI and WebAudio, never these
-- | (docs/kb/plans/hardware-through-the-rig.md). The FH-2 is one although it
-- | is reached over MIDI.
isInterface :: Destination -> Boolean
isInterface = case _ of
  DFh2Env _ -> true
  DFh2Gate _ -> true
  DFh2Voice _ -> true
  DEs9Gate _ -> true
  DEs9Cv _ -> true
  DPoly _ -> true
  _ -> false

carriesLine :: Destination -> Boolean
carriesLine = case _ of
  DMidi _ -> true
  DContinuo _ -> true
  -- A TRIGGER, despite being pitched. Each note is a fresh start-point CC and a
  -- fresh strike of a slice; there is no continuous pitch to slide along, so
  -- legato and portamento have nothing to act on. Saying `true` here would let
  -- Odonus tie notes together and suppress exactly the retriggers that ARE the
  -- notes.
  DRample _ -> false
  DRamplePoly _ -> false
  DFh2Env _ -> false
  DFh2Gate _ -> false
  -- A pitch line, as `DEs9Cv`; the converter tracks each note it is sent.
  DFh2Voice _ -> true
  DEs9Gate _ -> false
  DEs9Cv _ -> true      -- a pitch CV bus is a line; glide is exactly what it wants
  -- Also a line: its voices are pitched and legato within a voice is meaningful.
  -- The subtlety is that a note MIGRATING between voices must not glide — the
  -- arriving oscillator would audibly slide in from whatever it held before — so
  -- `Reef.Articulation` sets migration pitches, never slews them, regardless of this.
  DPoly _ -> true
  -- One strike of a sample: nothing to slide along.
  DSample _ -> false
  -- Struck, as a Plaits or Rings is through its TRIG input: each note a fresh
  -- trigger, so a tie or a slide has nothing to act on.
  DGeode _ -> false

wireOf :: Destination -> Maybe Wire
wireOf = case _ of
  DMidi d -> Just { port: d.port, channel: d.channel, noteOverride: Nothing, rample: Nothing }
  DFh2Env d -> Just { port: fh2Port, channel: d.slot, noteOverride: Nothing, rample: Nothing }
  -- The jack is not addressed here: it is baked into the MCV by fh2-config, and
  -- what selects it from this side is the NOTE. That asymmetry is the reason
  -- `DFh2Gate` carries both halves — see its comment.
  DFh2Gate d -> Just { port: fh2Port, channel: fh2GateChannel, noteOverride: Just d.note, rample: Nothing }
  DFh2Voice d -> Just { port: fh2Port, channel: d.channel, noteOverride: Nothing, rample: Nothing }
  DContinuo d -> Just { port: "continuo", channel: d.channel, noteOverride: Nothing, rample: Nothing }
  -- The trigger note is the note, always; the PITCH becomes a CC, and the emit
  -- path reads it off `rample` rather than from `note`.
  DRample d -> Just
    { port: d.port
    , channel: d.channel
    , noteOverride: Just d.trigger
    , rample: Just
        { voice: d.voice, trigger: d.trigger, slots: d.slots
        , pitchOfSlot0: d.pitchOfSlot0, settleMs: d.settleMs
        }
    }
  DEs9Gate _ -> Nothing
  DEs9Cv _ -> Nothing
  -- Not a MIDI wire, and not one wire at all: the allocator chooses among
  -- several per note. The rig's `Reef.Articulation` drives it instead.
  DPoly _ -> Nothing
  -- Not one wire either: the allocator picks a voice per note, so this is
  -- driven by the Rample pass rather than the per-leg fan-out.
  DRamplePoly _ -> Nothing
  -- Not MIDI: a /dirt/play from the rig (`Reef.Routing`'s voice legs).
  DSample _ -> Nothing
  -- Not a wire at all: the page plays it (`Routing.Out.geodeLegs`).
  DGeode _ -> Nothing

-- | es9-daemon's bus for an ES-9 panel jack (1-8).
es9JackBus :: Int -> Int
es9JackBus jack = jack + 7

-- | The VCO an ES-9 panel jack reaches, by its Amphora `vco-calibrations`
-- | label, for a mono pitch line. Patching, like `polyJacks`: DeepStar's
-- | CALIBRATION.md has the Tona on output 1, swept as `instruo-tona`.
es9JackVco :: Int -> Maybe String
es9JackVco = case _ of
  1 -> Just "instruo-tona"
  _ -> Nothing
