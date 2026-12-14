-- | Shared types for the Odonus grid: the knob-drag target algebra, the
-- | component State, and the Action set. Held low in the module DAG so every
-- | view module can refer to them without a cycle.
module Triggerfish.Odonus.Grid.Types
  ( KnobTarget(..)
  , Material(..)
  , Ground
  , targetRange
  , applyTarget
  , DragState
  , PendingInput
  , replayTimelineId
  -- Chunk / Mark / RegionEdge / RegionDrag / Logbook / PlayState / PlaySource
  -- now come from Capture.Types (#28), re-exported via the module below.
  , module Triggerfish.Capture.Types
  , module Triggerfish.Clips
  , module Reef.Gen
  , genLabel
  , genSub
  , marblesPadId
  , Stage(..)
  , stagePath
  , stageFromPath
  , TwisterField(..)
  , State
  , Action(..)
  , CellShortcut(..)
  , Slots
  ) where

import Triggerfish.Clips.Kept as ClipsKept
import Triggerfish.Library as Library
import Triggerfish.Amphora (LibItem)
import Prelude
import Triggerfish.Geode.Presets as GeodePresets
import Triggerfish.Geode.Synth (Synth)


import Data.Array (length)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Halogen as H
import Halogen.Widgets.Select as Select
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Reef.Input as RI
import Reef.Melichthys as Melichthys
import Reef.Route as Route
import Triggerfish.Harmony.Channel as Channel
import Triggerfish.Odonus.Samples as Samples
import Triggerfish.Odonus.Model as M
import Reef.Voices as RV
import Triggerfish.Odonus.Marbles as Marbles
import Triggerfish.Clips (NoteEvent, MidiClip)
-- The always-on capture types (logbook / marks / loop regions / replay play-state)
-- are now machine-agnostic in `Triggerfish.Capture.Types` (#28); imported here and
-- re-exported below so every Odonus view module reaches them unchanged.
import Triggerfish.Capture.Types (Chunk, Mark, RegionEdge(..), RegionDrag, PlaySource(..), PlayState, Logbook, Zoom)
import Data.Map (Map)
import Triggerfish.Preset (Preset)
import Triggerfish.Glyph (ChipView)
import Triggerfish.Transport (Sounding)
-- The gen-source descriptor moved to the portable reef package (Reef.Gen) so
-- generation runs on both runtimes; re-export it here under its historical home
-- (the `module Reef.Gen` in the export list) so every existing importer of
-- Grid.Types is unchanged, while the names stay in unqualified scope here.
import Reef.Gen
  ( GenKind(..), GenSource, genKinds, genDefaultRate, genDefaultAmt, rateMax
  , periodOf, toggleGen, setRate, setAmt )
import Binnacle (Binnacle)
import Binnacle.Midi as Midi
import Helm.Twister as HelmTwister
import Triggerfish.Routing.Model as RM
import Triggerfish.Routing.Out as RO
import Binnacle.Scheduler as Scheduler

-- | What the heads read. `Grid` is Odonus: sixteen cells and their grids.
-- | `Line` is Melichthys (`Reef.Melichthys`): the same heads over one long
-- | drawn line, on a page of its own. The component is one; this says which
-- | machine it is being, so which store it keeps, which panels it shows, and
-- | whether the rig has a voice for it to talk to (Melichthys has none yet).
data Material = Grid | Line

derive instance eqMaterial :: Eq Material

data KnobTarget
  = CellNote Int
  | CellDur Int
  | CellRatchet Int  -- per-cell retrigger count (RATCHET field)
  | CellVel Int      -- per-cell base velocity (VEL field)
  | HeadDir Int
  | HeadSpeed Int
  | HeadTransp Int
  | HeadOffset Int
  | HeadLen Int
  | HeadEntry Int    -- Melichthys: when the head comes in, half bars after a restart
  | LinePull         -- Melichthys: how much of the line its ground pulls to the chords
  | LineWave Int Int -- Melichthys: a wave over the line, and which control (1 cycles, 2 phase, 3 dyn, 4 bend)
  | HeadDiv Int      -- per-voice Euclidean pulse count (DIV) = k in E(k,n)
  | HeadEStep Int    -- per-voice Euclidean step count (STEPS) = n in E(k,n)
  | Spread
  | GateLen
  | SwingAmt          -- groove: % a step delays off-beat model steps (lives on State)
  | VelHuman          -- velocity humanise range ± (lives on State)
  | VelFloor          -- the VELOCITY source's limiter: its drift stays between
  | VelCeiling        -- these (`Reef.Odonus.limitVel`)
  | FanOff           -- Reichian FAN: spread head offsets into a canon
  | StaggerLen       -- Reichian STAGGER: ramp head lengths for metric phasing
  | HeadSpread       -- Reichian SPREAD: fan head transposes into a register-canon
  | GenRate GenKind  -- a source's randomisation rate, lives on State (see DragMove)
  | GenAmt GenKind   -- a source's mutation depth / intensity (0..100)

targetRange :: KnobTarget -> { lo :: Int, hi :: Int }
targetRange = case _ of
  CellNote _ -> { lo: 36, hi: 84 }
  CellDur _ -> { lo: 1, hi: 8 }
  CellRatchet _ -> { lo: 1, hi: 8 }
  CellVel _ -> { lo: 1, hi: 127 }
  HeadDir _ -> { lo: 0, hi: 2 }
  HeadSpeed _ -> { lo: 0, hi: length M.speedTable - 1 }
  HeadTransp _ -> { lo: -24, hi: 24 }
  HeadOffset _ -> { lo: 0, hi: 15 }
  HeadLen _ -> { lo: 1, hi: 16 }
  HeadEntry _ -> { lo: 0, hi: 64 }
  LinePull -> { lo: 0, hi: 100 }
  LineWave _ control -> case control of
    1 -> { lo: 1, hi: 32 }
    2 -> { lo: 0, hi: 15 }
    _ -> { lo: -100, hi: 100 }
  HeadDiv _ -> { lo: 0, hi: M.maxEsteps }
  HeadEStep _ -> { lo: 1, hi: M.maxEsteps }
  Spread -> { lo: 1, hi: 12 }
  GateLen -> { lo: 10, hi: 200 }
  SwingAmt -> { lo: 0, hi: 60 }
  VelHuman -> { lo: 0, hi: 40 }
  VelFloor -> { lo: 1, hi: 127 }
  VelCeiling -> { lo: 1, hi: 127 }
  FanOff -> { lo: 0, hi: 5 }
  StaggerLen -> { lo: 0, hi: 5 }
  HeadSpread -> { lo: 0, hi: length M.spreadVoicings - 1 }
  GenRate _ -> { lo: 0, hi: rateMax }
  GenAmt _ -> { lo: 0, hi: 100 }

applyTarget :: KnobTarget -> Int -> M.Odonus -> M.Odonus
applyTarget t v = case t of
  CellNote i -> M.setNote i v
  CellDur i -> M.setCellDur i v
  CellRatchet i -> M.setCellRatchet i v
  CellVel i -> M.setCellVel i v
  HeadDir h -> M.setHeadDir h v
  HeadSpeed h -> M.setHeadSpeedIx h v
  HeadTransp h -> M.setHeadTransp h v
  HeadOffset h -> M.setHeadOffset h v
  HeadLen h -> M.setHeadLen h v
  HeadEntry h -> Melichthys.setEntry h v
  LinePull -> Melichthys.setPull v
  LineWave w control -> Melichthys.setWave w control v
  HeadDiv h -> M.setHeadPulses h v
  HeadEStep h -> M.setHeadEuclidSteps h v
  Spread -> M.setSpread v
  GateLen -> M.setGatePct v
  FanOff -> M.fanOffsets v
  StaggerLen -> M.staggerLengths v
  HeadSpread -> M.spreadOctaves v
  VelFloor -> M.setVelFloor v
  VelCeiling -> M.setVelCeiling v
  SwingAmt -> identity     -- handled at State level in DragMove, not on Odonus
  VelHuman -> identity      -- handled at State level in DragMove, not on Odonus
  GenRate _ -> identity   -- handled at State level in DragMove, not on Odonus
  GenAmt _ -> identity     -- handled at State level in DragMove, not on Odonus

-- | `curVal` tracks the live value as the knob is dragged, so on release the
-- | lockstep client can broadcast the FINAL value as a Set* input (P4c). A knob
-- | edit syncs on release, not per-move — the backend jumps to the settled value.
type DragState = { target :: KnobTarget, startY :: Int, startVal :: Int, curVal :: Int }

-- | A locally-queued, tick-tagged input awaiting its beat (lockstep, P4c). A user
-- | gesture that must stay in sync with the rig is deferred: it's enqueued here at
-- | `step = soundingStep + buffer` AND broadcast to the BEAM tagged with the SAME
-- | step, so both runtimes apply it on the same model step and the co-simulation
-- | never flams. The Step loop drains entries whose `step` has arrived.
type PendingInput = { step :: Int, input :: RI.Input }

-- | `NoteEvent` (one emitted note in the scrolling monitor / logbook / clip) now
-- | lives in `Triggerfish.Clips` — the one shared definition — and is re-exported
-- | from this module (via `module Triggerfish.Clips` above), so existing importers
-- | are unchanged.

-- | `PlaySource` / `PlayState` (what a REPLAY loop is playing + its scheduling
-- | watermark) moved to `Triggerfish.Capture.Types` (#28) and are re-exported here.

-- | A captured performance clip is now `Triggerfish.Clips.MidiClip` (recording axis
-- | #27): the same self-contained, rebased-to-zero note buffer, promoted to a
-- | machine-agnostic library type with room for metadata (tags/notes/bpm/key). The
-- | old `patch` field became `MidiClip.context`. Persisted in the SHARED clip store
-- | (`Triggerfish.Clips.Store`), not the Odonus envelope.

-- | `Chunk` / `Mark` / `RegionEdge` / `RegionDrag` / `Logbook` (the always-on
-- | capture types) moved to `Triggerfish.Capture.Types` (#28) and are re-exported
-- | here, so every Odonus view module reaches them by their historical names.

-- | The display strings for each gen source — UI-only, so they stay here (the
-- | descriptor type `GenKind` itself, and the engine, live in `Reef.Gen`).
genLabel :: GenKind -> String
genLabel = case _ of
  GNotes -> "NOTES"
  GGate -> "GATE"
  GSkip -> "SKIP"
  GGlide -> "GLIDE"
  GLen -> "LEN"
  GRatchet -> "RATCHET"
  GHeads -> "HEADS"
  GTransp -> "INT"
  GPattern -> "PATTERN"
  GSpeed -> "SPEED"
  GKey -> "KEY · SCALE"
  GVel -> "VELOCITY"

genSub :: GenKind -> String
genSub = case _ of
  GNotes -> "pitch · Marbles"
  GGate -> "rest a step"
  GSkip -> "drop a step"
  GGlide -> "tie / slew"
  GLen -> "note length"
  GRatchet -> "retrigger roll"
  GHeads -> "voice combination"
  GTransp -> "per-head interval"
  GPattern -> "access pattern"
  GSpeed -> "voice speed"
  GKey -> "fifths · mode · degree"
  GVel -> "accent drift"

-- | DOM id of the Marbles X-Y pad, shared by the view (the element) and the
-- | handler (which looks it up to read pointer position).
marblesPadId :: String
marblesPadId = "tf-marbles-xy"

-- | DOM id of the REPLAY timeline, so a region drag can read the pointer's
-- | normalised X within it (via `Pointer.padNorm`) and map straight to a time.
replayTimelineId :: String
replayTimelineId = "tf-replay-timeline"

-- | The Odonus component's child-component slots. One entry so far: the shared
-- | Hylograph Select widget driving the KEY pane's SCALE picker. The whole view
-- | tree carries this row (concrete, not `()`), so any further shared widget is a
-- | one-line addition here rather than a tree-wide retype.
type Slots = ( scaleSelect :: Select.Slot Unit )

-- | **Odonus's STAGE** — the same mode axis Vetula has (`Vetula.App.Stage`),
-- | minus Hunt: Vetula is the harmonic authority, so Odonus has nothing to hunt.
-- | Two stages, and the names are shared across both machines deliberately.
-- |
-- |   * `Perform` — the instrument: scope · playheads · grid · generate · params.
-- |   * `Review` — the capture surface given the whole window, where a phrase is
-- |     big enough to pick out and lift into the clip library.
-- |
-- | A stage is what you're LOOKING AT, not what's running: the generator keeps
-- | generating in both, which is the whole point when you're listening for a bit
-- | worth lifting. The transport lives in the shell's top nav.
-- |
-- | This was `VPanels | VFull` (and `VLive | VReplay` before that). `VFull` was
-- | honest about being a size and so gave the surface no NAME — which is why the
-- | toggle read as `⛶ full` while Vetula called the same thing REPLAY. Naming it
-- | REVIEW on both machines fixes that: a verb, in the same mood as PERFORM, for
-- | a surface you go to in order to work, not to read an archive.
data Stage = Perform | Review

derive instance eqStage :: Eq Stage

-- | The URL segments for a stage (`Triggerfish.Route`). Odonus owns this
-- | vocabulary; the shell carries the segments opaquely.
stagePath :: Stage -> Array String
stagePath = case _ of
  Perform -> [ "perform" ]
  Review -> [ "review" ]

-- | The inverse. `Nothing` for anything unrecognised, so a stale or hand-typed
-- | URL switches machine and leaves the stage alone rather than guessing.
stageFromPath :: Array String -> Maybe Stage
stageFromPath = case _ of
  [ "perform" ] -> Just Perform
  [ "review" ] -> Just Review
  _ -> Nothing

-- | Which grid the MidiFighter Twister's 16 rotaries currently drive (bank 1). A
-- | PUSH switch selects it (row 1 = the four cell VALUE grids, row 2 = the three
-- | cell BOOLEAN grids + the MACRO pane); every rotary then edits that grid.
-- | NOTE/LEN/RATCHET/VEL set a per-cell value; GATE/SKIP/GLIDE set a per-cell
-- | boolean (right = on); MACRO maps the 16 rotaries onto the pane's global knobs
-- | (octave/degree/marbles, generation, feel) rather than per-cell.
data TwisterField
  = FNote | FLen | FRatchet | FVel
  | FGate | FSkip | FGlide
  | FMacro

derive instance eqTwisterField :: Eq TwisterField

-- | A kept progression of Vetula's, to play a line over: its chords are in
-- | `source`, as Vetula wrote them.
type Ground = { name :: String, keyLabel :: String, source :: String, kept :: Boolean }

type State =
  { odo :: M.Odonus
  , material :: Material     -- which machine this is being (never changes)
  -- the Binnacle as a clock, which every page has. `binnacle` below is the
  -- same one as the rig to talk to, and is Nothing for a machine the rig has
  -- no voice for, so that nothing here can speak to the rig as Odonus
  , timekeeper :: Maybe Binnacle
  -- Melichthys: an entry was moved since the heads last started, so what
  -- plays is not yet what the knobs say (FROM THE TOP lights)
  , entriesMoved :: Boolean
  -- Melichthys: Vetula's kept progressions, as this browser last had them
  , grounds :: Array Ground
  -- Melichthys: whether the ground's chords are held on its strings
  , strings :: Boolean
  -- Melichthys: the list of progressions to pick a ground from is open
  , groundOpen :: Boolean
  , sounding :: Sounding     -- the ONE transport value (control-surface MISU refactor):
                             -- Silent = stopped, Local = play local Web-MIDI, Rig = rig
                             -- authoritative (muted locally). Replaces running/master/audible.
  -- Per-head rig routing (4 entries) + whether its config modal is open.
  , dragging :: Maybe DragState
  , dragSub :: Maybe H.SubscriptionId
  , notes :: Array NoteEvent
  , logbook :: Logbook            -- always-on performance capture (#151)
  , stage :: Stage                -- Perform (the instrument) | Review (the capture surface)
  , selEuclid :: Maybe Int        -- which voice's Euclid ring is selected for arrow-key
                                  -- editing (`Triggerfish.Ui.Euclid`); Nothing = none.
                                  -- Selection-before-editing, as in Selene: the ring is
                                  -- read at a glance and changed deliberately.
  , playing :: Maybe PlayState    -- a REPLAY loop in flight (Nothing = not replaying)
  -- The rig keeps the marks and plays the loops (Capture.RigLoops): true once
  -- it has said so, and from then this page holds no loop of its own.
  , rigLoops :: Boolean
  -- when it last asked (perf ms): until the rig answers it asks every two
  -- seconds, since a request sent before the socket opens is lost
  , rigAsked :: Number
  -- ✂ armed, and the stretch being dragged to cut (Capture.View)
  , cutting :: Boolean
  , cutSel :: Maybe { from :: Number, to :: Number }
  , regionDrag :: Maybe RegionDrag  -- a loop-region resize/slide in progress
  , cardShut :: Maybe Int           -- the mark whose loop card was put away
  , contextOpen :: Boolean          -- REPLAY control card: harmonic-context panel open
  , codeOpen :: Boolean             -- REPLAY control card: the mark as code
  , zoom :: Zoom                    -- REPLAY: how much of the take the surface shows
  , clipsKept :: Maybe ClipsKept.Kept  -- the clip library's hold on Amphora
  , clips :: Array MidiClip         -- captured clips (shared library, #27), newest-first
  , twisterField :: TwisterField    -- which cell attribute the Twister's rotaries drive (bank 1)
  -- The Twister's lights (`Triggerfish.Odonus.Twister`): its output, the last
  -- position it reported per CC, and the last ring written per CC.
  , twisterOut :: Maybe Midi.MidiOut
  -- what an open MIDI session holds, let go before another opens (the web's
  -- MIDI toggle): its subscription and the Twister's listener
  , midiSession :: { sub :: Maybe H.SubscriptionId, unlisten :: Effect Unit }
  , twisterHeard :: Map Int Int
  , twisterLit :: Map Int Int
  , binnacle :: Maybe Binnacle
  , nowMicros :: Number
  -- Every MIDI output port, plus the routing table saying which of them each
  -- head uses. Replaces the pair of hardcoded handles (IAC + FH-2) that shipped
  -- earlier today: routing is DATA now, resolved per leg at emit time, so a head
  -- can fan out to any number of destinations on any number of devices.
  -- See Triggerfish.Routing.Model.
  , outs :: RO.Outs
  , routing :: RM.Table
  , clockTempo :: Number
  , clockLocked :: Boolean
  , clockBeat :: Number
  -- the drawer's word after something it can take back (a delete), and the
  -- last delete, which its undo puts back where it was
  , notice :: String
  , undoDelete :: Maybe { at :: Int, preset :: Preset }
  -- the named presets the rig's stage holds, by word (StageCopy), which
  -- `odonus $ "<a b>"` recalls; Nothing until the stage answers a subscribe
  , stagePatches :: Maybe (Map String String)
  -- the presets as Amphora keeps them (`Triggerfish.Library`); Nothing until opened
  , shelf :: Maybe (Library.Shelf Preset)
  , headNote :: Array (Maybe Int)  -- the held/sounding MIDI note per head (4)
  -- In Solo, the allocators of the instruments the page plays itself (the
  -- Rample as one instrument), as Reef.Articulation leaves them each step.
  -- Empty means "start fresh": playStep makes them.
  , soloPolys :: Array RV.Voices
  -- In Solo, each line's plain note still sounding and when it ends
  -- (Reef.Articulation's `sounding`): its note-off is still to be sent.
  , soloSounding :: Array (Maybe { pitch :: Int, untilMs :: Number })
  , polyNote :: Maybe String  -- why poly calibration is missing, if it is
  -- The `vco-calibrations` fetch, handed to the rig with the routing so its
  -- ES-9 lines and poly instruments play in tune.
  , vcoTables :: Array LibItem
  , swing :: Number          -- groove: fraction of a step that off-beats lag (0..0.6)
  , velHumanize :: Int       -- velocity jitter range ± (0 = dead-flat)
  , gen :: Array GenSource    -- the randomisation matrix — one source per aspect
  , genSpread :: Number       -- Marbles X-Y pad: spread ∈ [0,1] (NOTES source)
  , genBias :: Number         -- Marbles X-Y pad: bias ∈ [0,1] (NOTES source)
  , genSeed :: Marbles.Seed   -- the shared PRNG every source draws from
  , genFrozen :: Boolean      -- all generation paused (config kept) — synced via SetFrozen
  , pending :: Array PendingInput  -- lockstep (P4c): tick-tagged inputs awaiting their step
  , nextModelStep :: Int     -- lockstep (P5): the absolute model step the NEXT Step loop will
                             -- emit. `odo`/`gen`/`genSeed` are exactly that step's input, so a
                             -- handoff stamped with this step (`reef-sim-at`) plays the pushed
                             -- state on the SAME absolute step on the BEAM — phase-zero by
                             -- construction (no more +1-step / +1-beat flam on Push).
  , unisonMask :: Int           -- which groups UNISON copies from head I
  , voicesOpen :: Boolean       -- the VOICES modal is showing
  , soundOpen :: Boolean        -- the SOUND modal is showing
  , soundCurious :: Boolean     -- Calcite shown among the heads' sounds (a double click on SOUND)
  -- the synths and presets the SOUND modal shows, read when it opens
  , soundLib :: { synths :: Array Synth, presets :: Array GeodePresets.Preset }
  -- the last FORM stamped: its name, the pattern head I read when it was laid
  -- (a form is written in head I's reading order), and the notes it wrote, so
  -- the shelf can say "written for I's DIAGONAL" while the grid still holds it
  , stamped :: Maybe { form :: String, patternIx :: Int, notes :: Array Int }
  , collapsed :: Array String  -- panel labels currently collapsed (accordion)
  , lastTap :: String          -- last toggle target (debounce the double-dispatch)
  , lastTapMicros :: Number
  -- One-shot connect-time rig reconcile: false until the first Frame fires a
  -- `hush` to the rig (clears any voices orphaned by a PREVIOUS session's push —
  -- a reload starts with nothing armed, so the rig should start silent, and the
  -- arm/disarm rig-stop is edge-triggered with no "leaving Rig" edge on reload).
  -- Hidden from the user; arming re-pushes. Odonus hosts it as the always-first-
  -- mounted instrument (the shell owns no rig socket).
  , reconciled :: Boolean
  -- The harmony feeds this page last took from the rig's `odonus/feeds`
  -- (Triggerfish.Odonus.Feeds): applied here unless the rig is sounding,
  -- whose own moves then arrive as reef-inputs.
  , feedsSeen :: Route.Feeds
  -- web only (`Harmony.Channel`): what this page takes from a Vetula open in
  -- the same browser, what it last heard, and the chord it last gave the
  -- output, so a repeat is not queued
  , follow :: Channel.Follow
  , vetulaHeard :: Maybe Channel.Heard
  , chordSent :: Maybe (Array Int)
  -- Odonus's patterns sampled by the rig for this page to play itself
  -- (Triggerfish.Odonus.Samples): what it holds, what it last asked for, and
  -- the sample last applied (applied only when it changes, as the rig does).
  , samples :: Samples.Samples
  , sampleAsked :: Maybe { key :: String, from :: Int }
  , lastSample :: Maybe String
  -- the harmony routes as written (`routing/harmony`), for a mark's context
  , routesText :: Maybe String
  -- Odonus's locks (`odonus/locks`): inputs keeping its own scale, a route
  -- there held off (docs/kb/plans/routing-in-tidal.md)
  , locks :: Route.Locks
  -- The unified glyph-chip PRESET bank (docs/DESIGN-scene-modal.md): captured live
  -- patches, anonymous or named, freely intermixed — distinct from the named SCENE
  -- library. `identity` is the parked preset's text (the chip glyph; ghosts when the
  -- live patch diverges from it); `lastChip` guards the Frame → shell status-board
  -- emit so it only raises on change.
  , presets :: Array Preset
  , identity :: Maybe String
  , lastChip :: Maybe ChipView
  }

-- | A per-cell card's buttons: set one parameter on every cell at once, or roll
-- | it. Each becomes ordinary absolute cell edits (`SetCellVel`, `ToggleGate` …),
-- | so the rig follows with nothing new on the wire, and a roll is drawn here
-- | and sent as its values.
data CellShortcut
  = VelAll Int
  | VelAccent
  | VelRoll          -- a velocity a cell, drawn inside the drift limit
  | DurAll Int
  | DurRoll
  | RatchetAll Int
  | RatchetRoll
  | GateAll Boolean
  | GateRoll
  | SkipAll Boolean
  | SkipRoll
  | GlideAll Boolean
  | GlideRoll

data Action
  = Initialize
  | Step Scheduler.Tick
  | Frame
  | LibraryChanged         -- the presets changed in Amphora (another page)
  | RigFrame String         -- a frame from the rig: an `odonus` move's tagged gestures to follow
  -- every output port, opened
  | MidiReady RO.Outs
  | ClipsChanged    -- the clip library changed in Amphora (another page or browser)
  | RoutingStored   -- another tab saved the routing table (the dashboard's router)
  | ToggleGlide Int
  | ToggleGate Int
  | ToggleSkip Int
  | SetAllNotes Int
  | Shortcut CellShortcut   -- one of a card's buttons: every cell at once
  | SeedMelody              -- fill cells with a random in-harmony melodic line
  | StampForm Int           -- lay a named figure (Odonus.Forms) into the note field
  | ToggleHeadMute Int
  | SetHeadMask Int
  | CyclePattern Int
  | SetHeadDir Int Int      -- head, direction (0 fwd / 1 back / 2 pend) — radio
  | SetHeadSpeed Int Int    -- head, speedIx — two-row speed radio
  | NudgeHeadPulses Int Int  -- head, ±delta (k) — relative Euclid edit
  | NudgeHeadSteps Int Int   -- head, ±delta (n) — relative Euclid edit
  | SelectEuclid Int         -- click a voice's Euclid ring: select it for arrow-key editing
  | DeselectEuclid Int       -- that ring lost focus (a click anywhere else): drop the selection
  | EuclidKey KeyboardEvent  -- a keystroke on the focused ring; arrows nudge k / n
  | UnifyHeads Int          -- the head every head copies (0..3)
  | DrawLine Int            -- Melichthys: a new line of this many bars, its seed drawn here
  | RestartLine             -- Melichthys: every head from the top, each at its entry
  | SetLineWave Int Int Int -- Melichthys: wave, control, value (the shape buttons)
  | PickGround String       -- Melichthys: play over this kept progression of Vetula's ("": none)
  | SetLineEvery Int        -- Melichthys: bars to a chord of the ground
  | ReadGrounds             -- Melichthys: read Vetula's kept progressions again
  | ToggleGroundList        -- Melichthys: open or close the list of progressions
  | ToggleStrings           -- Melichthys: the ground's chords on its strings, or not
  | ToggleUnisonGroup Int   -- a group's bit
  | SetUnisonMask Int       -- ALL or NONE
  | ToggleVoicesModal
  | ToggleSoundModal
  | HeadPreset Int String   -- a head's sound, "<engine>:<preset>", on its synth (or part)
  | RevealCalcite           -- the easter egg: Calcite among the heads' sounds
  | HeardVetula Channel.Heard  -- web: Vetula said its key and chord
  | SetFollow Channel.Follow   -- web: what to take from Vetula
  | PlayHere (Array Int)    -- these heads on their parts of the odonus synth
  | SetVoicesText String    -- a VOICES strategy as its text; "off" clears
  | SetHeadRestart Int Boolean  -- head, its pattern restarting with its ring
  | SetHeadInvert Int Boolean   -- head, its melody upside down
  | PhaseShift Int          -- Reichian PHASE ±: rotate the whole canon
  | CycleScaleType Int
  | PickScale String          -- jump to a named preset scale (the Select widget)
  | ToggleDist
  | SetRoot Int
  | SetOutChromatic Boolean   -- Odonus's own Output choice: chromatic, or the grid's set
  | Unroute Route.Input       -- take a harmony route off an input: Odonus's own again
  | ToggleLock Route.Input    -- the padlock: keep Odonus's own scale here, or yield to a route
  | SetOctave Int
  | SetDegShift Int
  | ToggleScaleNote Int
  | MarkNow                 -- flag "a good bit" at the current instant (logbook)
  | DeleteMark Int          -- drop a flagged instant
  | DismissCard Int         -- put the loop card away (the mark's id); the loop plays on
  | ClearLog                -- purge the whole logbook manually
  | SetStage Stage          -- switch stage: Perform (instrument) | Review (capture)
  | PlayRegion Int          -- start looping the region around mark i (REPLAY)
  | StopPlay                -- stop the REPLAY loop
  | RegionDown Int RegionEdge Int Int  -- grab a region: markIdx, edge, clientX, clientY
  | RegionMove Int Int      -- pointer moved during a region drag: clientX, clientY
  | RegionUp                -- release a region drag (click→play, or finalize resize)
  | SetHeadClock Int Int    -- head, 0 its steps | 1 its notes' lengths (lockstep)
  | ArmCut                  -- ✂: the next drag across the surface selects a stretch to cut
  | CutDown Int Int         -- the cut's drag starts: clientX, clientY
  | TrimLog                 -- cut all but the marks' windows (on the rig)
  | UndoLog                 -- put back the last cut or trim (on the rig)
  | SaveMarkScene Int       -- promote a mark's captured patch into the SCENES list
  | SaveMarkClip Int        -- lift a mark's region out as a captured clip (#151, R2d)
  | PlayClip Int            -- audition a captured clip (loops, like a region)
  | RenameClip Int String   -- rename a captured clip (commits on blur; persists)
  | DeleteClip Int          -- drop a captured clip
  | ToggleContext           -- REPLAY card: show/hide the active mark's harmonic context
  | ToggleCode              -- REPLAY card: show/hide the active mark as code
  | MarkToLimulus Int       -- hand mark i, as code, to Limulus (stage-paste)
  | SetZoom Zoom            -- REPLAY: whole / last N / crop to a loop
  | SetOdoClock Int
  | KnobDown KnobTarget Int
  | DragMove Int
  | DragEnd
  | ToggleGen GenKind          -- enable/disable a randomisation source
  | ToggleFreeze               -- pause / resume ALL generation (deferred-on-both)
  | MarblesPad Int Int Int     -- X-Y pad: clientX, clientY, buttons (read sync)
  | MarblesRoll                -- one-shot: regenerate all cell notes now
  | ReseedTo Int               -- pin the PRNG seed to a known value (golden tests):
                               -- sets genSeed = seedFrom n; the next Push hands the
                               -- fixed seed to the rig for a reproducible take
  | CollapsePanel String       -- fold a panel to a tab (idempotent)
  | ExpandPanel String         -- reopen a panel (idempotent)
  | PushToRig                  -- encode the whole Odonus record (Reef.Protocol)
                               -- and send it over the rig WS as `reef-odonus <json>`,
                               -- to run on the BEAM via the shared reef engine
  | TwisterMsg HelmTwister.TwisterMsg  -- from the MidiFighter Twister, past Helm's press-nudge guard
  | TwisterOut Midi.MidiOut    -- the Twister's output was found: its rings can be lit
  | TwisterListening (Effect Unit)  -- the Twister's listener, to let go of later
  -- VOICE config: which FH-2 polyenv envelopes each head fires.
                               -- (status, data1, data2). Bank 1: encoders 0..15 map
                               -- 1:1 onto the 16 cells — rotate sets the cell note
                               -- (absolute), push toggles SKIP. Decoded in the handler.
