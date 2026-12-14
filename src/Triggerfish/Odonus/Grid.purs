-- | The Odonus grid + four-head bank, Hainbach dress. The 16 cells are shown
-- | as parameter-major small multiples — a NOTE field of value knobs, then
-- | GATE / SKIP / GLIDE / LENGTH fields — over a bank of four playheads; each
-- | head carries a René-style access **pattern** shown as a small-multiple
-- | thumbnail beside its direction / speed / interval knobs, and a 16-switch
-- | head-activation matrix cuts between playhead combinations. Aesthetic:
-- | Swiss rigor × vintage-lab materiality (see BRIEF.md).
module Triggerfish.Odonus.Grid (component, Output(..), module Material) where

import Prelude

import Triggerfish.Web as Web

import Data.Array (any, catMaybes, concatMap, deleteAt, elem, filter, find, findIndex, head, insertAt, length, mapMaybe, mapWithIndex, modifyAt, null, range, replicate, updateAt, (!!))
import Data.Map as Map
import Data.Foldable (foldl, for_)
import Data.Int (ceil, floor, round, toNumber)
import Data.Int.Bits as Bits
import Data.Ord (abs)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Traversable (traverse)
import Effect.Random (randomInt)
import Effect (Effect)
import Effect.Aff (attempt)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Data.Either (Either(..), hush)
import Simple.JSON (readJSON)
import Reef.Vetula.NoteText (parseProgression)
import Data.String.CodeUnits (take)
import Effect.Timer (setInterval)
import Halogen as H
import Halogen.HTML as HH
import Halogen.Subscription as HS
import Triggerfish.Capture.Types (Zoom(..))
import Triggerfish.Capture.View as CaptureView
import Triggerfish.Odonus.Model as M
import Triggerfish.Poly as Poly
import Triggerfish.Capture.RigLoops as RL
import Triggerfish.Capture.Runs (Axis)
import Triggerfish.Capture.Runs as Runs
import Triggerfish.Odonus.Marbles as Marbles
import Triggerfish.Odonus.Gen as Gen
import Triggerfish.Odonus.Forms as Forms
import Triggerfish.Ui.Pointer as Pointer
import Binnacle as Binnacle
import Binnacle.Clock as Clock
import Binnacle.Midi as Midi
import Helm.Twister as HelmTwister
import Helm.Twister.Guard as Guard
import Helm.WebMIDI as WebMIDI
import Triggerfish.Odonus.Twister (twisterScale)
import Triggerfish.Odonus.Twister as Tw
import Binnacle.Scheduler as Scheduler
import Binnacle.Time as Time
import Triggerfish.Geode as Geode
import Binnacle.Transport as Transport
import Reef.Input as RI
import Reef.Route as Route
import Triggerfish.Harmony.Channel as Channel
import Triggerfish.Odonus.Feeds as Feeds
import Triggerfish.Odonus.Samples as Samples
import Reef.Engine (Patterns, odoPatterns)
import Reef.Articulation as Art
import Reef.Calibration (Table)
import Reef.Render as Render
import Effect.Console as Console
import Reef.Protocol (decodeTagged, encodeInput, encodeSim, encodeTagged)
import Data.String (Pattern(..), drop, indexOf, stripPrefix, take, trim) as Str
import Web.Event.Event (EventType(..), preventDefault)
import Web.Event.EventTarget (addEventListener, eventListener, removeEventListener)
import Web.HTML (window)
import Web.HTML.Window as Window
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.MouseEvent as ME
import Triggerfish.Odonus.Grid.Types
  ( Action(..), Material(..), CellShortcut(..), GenKind(..), KnobTarget(..), Stage(..), stagePath, stageFromPath, RegionEdge(..), PlaySource(..), TwisterField(..), Logbook, NoteEvent, Slots, State, applyTarget, genDefaultAmt, genDefaultRate, genKinds, genLabel
  , marblesPadId, rateMax, replayTimelineId, setAmt, setRate, targetRange
   )
import Triggerfish.Scale (scaleTypes)
import Triggerfish.Odonus.Grid.Types (Material(..)) as Material
import Reef.Melichthys as Melichthys
import Triggerfish.Odonus.View.Line (linePanel)
import Triggerfish.Transport (Sounding(..))
import Triggerfish.Odonus.Grid.Widgets (style)
import Triggerfish.Odonus.Logbook as Logbook
import Triggerfish.Odonus.View.Scope (scopePanel)
import Triggerfish.Odonus.View.Playheads (playheadsPanel)
import Triggerfish.Odonus.View.Playheads as Playheads
import Triggerfish.Odonus.View.Voices (voicesModal)
import Triggerfish.Odonus.View.Sound as Sound
import Data.Array as Array
import Triggerfish.Geode.Firmware (firmwareKey)
import Triggerfish.Geode.Instruments as Instruments
import Triggerfish.Geode.Presets as Presets
import Triggerfish.Geode.Synth as Synth
import Triggerfish.Ui.Euclid as Euclid
import Triggerfish.Odonus.View.Grid (gridPanel)
import Triggerfish.Odonus.View.Replay (replayPanel)
import Triggerfish.Odonus.View.Nav (riverControls)
import Triggerfish.Odonus.Patch (asCode, harmonicSummary, loadText, markText, nowText, patchText, recallText, recallGestureText, soundingOf)
import Triggerfish.Odonus.Store as Store
import Reef.Odonus (unisonAll) as ROdo
import Triggerfish.Clips as Clips
import Triggerfish.Clips.Kept as ClipsKept
import Triggerfish.Clips.Store as ClipStore
import Triggerfish.Amphora as Amphora
import Triggerfish.Glyph as G
import Triggerfish.Browser as Browser
import Harmonia.Chord (modeIntervals)
import Vetula.KeyLabel (parseKeyLabel)
import Triggerfish.Library as Library
import Triggerfish.Preset (Preset, indexOfContent, newPreset, presetAlias, presetDoc, rename, withWords)
import Triggerfish.Odonus.Stage as OStage
import Triggerfish.StageCopy as StageCopy
import Triggerfish.Odonus.Lepidoptera (parsePatch, printPatch)
import Triggerfish.SourceQuery (Query(..))
import Triggerfish.Routing.Model as RM
import Triggerfish.Routing.Out as RO
import Reef.Routing as RR
import Triggerfish.Routing.Store as RStore
import Triggerfish.Odonus.View.Generate (generatePanel, cellParamsPanel)

-- | The upward message to the shell: Odonus's identity-chip view (or `Nothing` when
-- | nothing is parked), for the six-machine status board. Raised from the Frame loop
-- | only when the view changes (see `chipViewOf`). Mirrors Balistes/Selene's Output.
-- | `StageChanged` carries the new stage's URL segments so the shell can write
-- | the hash. Push, not poll — the shell would otherwise have to interrogate
-- | every machine on a timer to notice a mode change it didn't cause.
-- | `Marked at`: a mark was made, named by its time, so the shell can gather
-- | the rest of the rig's state for it.
data Output = IdentityChanged (Maybe G.ChipView) | StageChanged (Array String) | Marked Number

component :: forall i m. MonadAff m => Material -> H.Component Query i Output m
component material =
  H.mkComponent
    { initialState: \_ ->
        { odo: if material == Line then Melichthys.fresh else M.defaultOdonus
        , material, timekeeper: Nothing, entriesMoved: false, grounds: [], strings: true, groundOpen: false
        , sounding: Silent, dragging: Nothing, dragSub: Nothing
        , notes: [], logbook: Logbook.emptyLog, stage: Perform, selEuclid: Nothing, playing: Nothing, rigLoops: false, rigAsked: 0.0, cutting: false, cutSel: Nothing, regionDrag: Nothing, cardShut: Nothing, contextOpen: false, codeOpen: false, zoom: Whole, clipsKept: Nothing, clips: [], twisterField: FNote, twisterOut: Nothing, midiSession: { sub: Nothing, unlisten: pure unit }, twisterHeard: Map.empty, twisterLit: Map.empty, binnacle: Nothing, nowMicros: 0.0
        , outs: [], routing: RM.defaultTable, clockTempo: 120.0, clockLocked: false
        , clockBeat: 0.0
        , notice: "", undoDelete: Nothing, stagePatches: Nothing, shelf: Nothing
        , headNote: [ Nothing, Nothing, Nothing, Nothing ]
        -- No tables yet: fetched from Amphora on Initialize. Until then the rig
        -- plays its ES-9 voices uncorrected.
        , soloPolys: []
        , soloSounding: [ Nothing, Nothing, Nothing, Nothing ]
        , polyNote: Just "calibration tables not loaded"
        , vcoTables: []
        , swing: 0.0, velHumanize: 12
        , gen: map (\k -> { kind: k, on: false, rate: genDefaultRate k, amt: genDefaultAmt k }) genKinds
        , genSpread: 0.5, genBias: 0.5, genSeed: Marbles.seedFrom 1, genFrozen: false, unisonMask: 59, voicesOpen: false, soundOpen: false, soundCurious: false, soundLib: { synths: [], presets: [] }, stamped: Nothing, pending: [], nextModelStep: 0
        -- SOURCE folds away by default: the dedicated TIDAL tab is the
        -- one-stop view of the whole setup; Odonus's own eDSL pane is for
        -- when you want to inspect just this module.
        , collapsed: [ "SOURCE" ], lastTap: "", lastTapMicros: 0.0
        , reconciled: false, feedsSeen: { grid: Route.Unfed, out: Route.Unfed }, follow: Channel.FollowOff, vetulaHeard: Nothing, chordSent: Nothing
        , samples: Samples.noSamples, sampleAsked: Nothing, lastSample: Nothing, routesText: Nothing, locks: []
        , presets: [], identity: Nothing, lastChip: Nothing }
    , render
    , eval: H.mkEval H.defaultEval
        { handleAction = handleAction, handleQuery = handleQuery, initialize = Just Initialize }
    }

-- | Answer the shell: the current eDSL (TIDAL tab), or adopt the rack's shared
-- | free-run baseline so all modules share a downbeat with no rig.
handleQuery :: forall m a. MonadAff m => Query a -> H.HalogenM State Action Slots Output m (Maybe a)
handleQuery = case _ of
  SetRouting t k -> do
    H.modify_ _ { routing = t }
    pushRouting
    pure (Just k)
  AskMarkText reply -> do
    s <- H.get
    pure (Just (reply (markText s)))
  AddMarkSnapshot at machine text next -> do
    H.modify_ \s -> s { logbook = Logbook.addSnapshot at { machine, text } s.logbook }
    pure (Just next)
  AskSource reply -> do
    s <- H.get
    pure (Just (reply (patchText s)))
  PutSource _ next -> pure (Just next)   -- shell never rewrites Odonus's patch
  -- No in-machine lane view yet; the rack-wide TIDAL page still owns this one.
  PutLane _ _ next -> pure (Just next)
  -- Routed in from the URL. Goes through `handleAction SetStage` rather than
  -- writing `stage` directly, so arriving by link gets the same hush/clear
  -- treatment as clicking the tab — a URL must not be a laxer path into a stage.
  SetStagePath segs next -> do
    s <- H.get
    for_ (stageFromPath segs) \stg ->
      when (stg /= s.stage) (handleAction (SetStage stg))
    pure (Just next)
  AskClock reply -> do
    s <- H.get
    pure (Just (reply { tempo: s.clockTempo, locked: s.clockLocked }))
  SyncFree startMicros tempo next -> do
    s <- H.get
    for_ s.timekeeper \bin ->
      liftEffect (Clock.setFreeBaseline (Binnacle.clock bin) { startMicros, tempo })
    pure (Just next)
  -- The ONE transport query (control-surface MISU refactor). The shell pushes this
  -- machine's derived `Sounding`; we edge-detect and act:
  --   * leaving Local  → note-off held local voices (the scheduler keeps ticking).
  --   * leaving Rig    → per-voice `reef-stop` (silence just THIS rig voice).
  --   * entering Rig   → full `reef-sim-at` handoff (re-issuing Rig re-hands-off).
  -- Local emission is gated on `sounding == Local`; rig streaming on `== Rig`.
  SetSounding s next -> do
    st <- H.get
    let wasLocal = st.sounding == Local
        nowLocal = s == Local
    -- Geode legs play in either mode, so any stop closes their gates
    when (st.sounding /= Silent && s == Silent) (liftEffect Geode.silence)
    when (wasLocal && not nowLocal) do
      -- Let go of every held note and every voice an allocator still thinks
      -- is sounding: a transport that merely stops ticking would leave them.
      let solo = RO.soloRouting st.outs st.routing (map RM.SOdonusHead [ 0, 1, 2, 3 ])
      _ <- liftEffect $ RO.sendAll st.outs (Art.releaseAll solo st.headNote st.soloSounding st.soloPolys)
      liftEffect (hushStrings st)
      H.modify_ _ { soloPolys = [], soloSounding = map (const Nothing) st.soloSounding }
    H.modify_ \s' -> s'
      { sounding = s
      -- a sample applied before is no guide to what this mode has taken
      , lastSample = Nothing, sampleAsked = Nothing
      , headNote = if wasLocal && not nowLocal then map (const Nothing) s'.headNote else s'.headNote }
    when (st.sounding == Rig && s /= Rig) $
      for_ st.binnacle \bin -> liftEffect $ Transport.send (Binnacle.socket bin) "reef-stop"
    when (s == Rig) (handleAction PushToRig)
    pure (Just next)
  AskSounding reply -> do
    s <- H.get
    pure (Just (reply s.sounding))
  -- A5 library manager: Odonus's named presets. LoadEntry cold-loads one
  -- (hard playhead reset); import keeps one (parsePatch self-guards on
  -- `odonusPatch`).
  AskLibrary reply -> do
    s <- H.get
    pure (Just (reply (namedPatches s.presets)))
  LoadEntry i next -> do
    H.modify_ \s -> case namedPatches s.presets !! i of
      Just sc -> loadText sc.text s
      Nothing -> s
    persistAll
    pure (Just next)
  ImportText txt reply -> case parsePatch txt of
    Just p -> do
      H.modify_ \s -> s { presets = s.presets <> [ newPreset (printPatch p) (Just p.name) ] }
      persistAll
      pure (Just (reply true))
    Nothing -> pure (Just (reply false))
  -- The shell's CAPTURE hotkey: bank the live patch as a preset and park identity
  -- on it (the chip shows the freshly-minted glyph, held). See captureNow.
  Capture next -> do
    captureNow
    pure (Just next)
  -- The status-board chip's recall menu: report each preset as its glyph alias +
  -- optional name + star flag; recall / star / delete a chosen preset.
  -- The browser drawer: the presets, name first (docs/kb/plans/the-deck.md).
  -- Recalled in one of four ways; a named one drags into Limulus.
  AskBrowser reply -> do
    s <- H.get
    let
      preset i p = { slot: i, name: fromMaybe "untitled" p.name, icons: (G.glyphOf p.content).icons, tag: "", current: s.identity == Just p.content, section: "", builtin: false, drag: OStage.patchDrag p, hint: OStage.patchHint p, actions: [ "delete" ] }
    pure (Just (reply { title: "Presets", modes: true, keep: "keep", keepTip: "keep adds the pattern playing now, as a new row", notice: s.notice, rows: mapWithIndex preset s.presets }))
  BrowserRecall i r next -> do
    H.modify_ _ { undoDelete = Nothing, notice = "" }
    s <- H.get
    for_ (keptText s i) \text -> recallWith text r
    pure (Just next)
  BrowserKeep next -> do
    captureNow
    pure (Just next)
  -- the drawer's undo, after a delete
  BrowserUndo next -> do
    s <- H.get
    for_ s.undoDelete \d -> do
      H.modify_ _ { presets = fromMaybe (s.presets <> [ d.preset ]) (insertAt d.at d.preset s.presets), undoDelete = Nothing, notice = "" }
      persistAll
    pure (Just next)
  -- a row's action: delete (the drawer asks first; undoable)
  BrowserAction i act next -> do
    s <- H.get
    for_ (s.presets !! i) \p -> case act of
      "delete" -> do
        H.modify_ _ { presets = fromMaybe s.presets (deleteAt i s.presets), undoDelete = Just { at: i, preset: p }
                    , notice = "Deleted " <> fromMaybe "untitled" p.name }
        persistAll
      _ -> pure unit
    pure (Just next)
  -- FREEZE lives in the shared bar, lit while generation is held; read with
  -- the pending edits applied, so it is lit as soon as it is pressed.
  AskBar reply -> do
    st <- H.get
    let frozen = (effectiveSim st).frozen
        voicesOn = case (effectiveSim st).odo.voices of
          Just _ -> true
          Nothing -> false
    pure $ Just $ reply
      { tabs: [], marks: "", icons: [], rebusTip: "", pickers: [], help: "", helpPulse: false, layers: []
      , chips:
          [ { id: "freeze", label: if frozen then "FROZEN" else "FREEZE"
            , icons: [ { icon: "snowflake", color: if frozen then "#2b5878" else "#3f3c33" } ]
            , active: frozen, attention: false
            , tip: "hold every generator still (their settings kept), to hear or save a moment before it drifts" }
          , { id: "sound", label: "SOUND"
            , icons: [ { icon: "music", color: "#3f3c33" } ]
            , active: false, attention: false
            , tip: "what each head sounds like: a preset per head, on its part of the odonus synth" }
          , { id: "voices", label: "VOICES"
            , icons: [ { icon: "layer-group", color: if voicesOn then "#7a5a1c" else "#3f3c33" } ]
            , active: voicesOn, attention: false
            , tip: "harmonise head I's tune: a voicing and a rule per head" } ]
      }
  BarAction act next -> do
    when (act == "chip:freeze") (handleAction ToggleFreeze)
    when (act == "chip:voices") (handleAction ToggleVoicesModal)
    when (act == "chip:sound") (handleAction ToggleSoundModal)
    pure (Just next)
  BrowserDrop _ next -> pure (Just next)
  BrowserRename i name next -> do
    H.modify_ \s -> s { presets = rename i (Str.trim name) s.presets, undoDelete = Nothing, notice = "" }
    persistAll
    pure (Just next)
  AskBank reply -> do
    s <- H.get
    pure (Just (reply (mapWithIndex (\i p -> { slot: i, alias: presetAlias p, name: fromMaybe "" p.name, starred: p.starred }) s.presets)))
  RecallSlot i next -> do
    recallPreset i
    pure (Just next)
  StarSlot i next -> do
    H.modify_ \s -> s { presets = fromMaybe s.presets (modifyAt i (\p -> p { starred = not p.starred }) s.presets) }
    persistAll
    pure (Just next)
  DeleteSlot i next -> do
    H.modify_ \s -> s { presets = fromMaybe s.presets (deleteAt i s.presets) }
    persistAll
    pure (Just next)

-- | Bank the live patch as a preset — the CAPTURE hotkey. DEDUPS by content (an
-- | unchanged authored patch ⇒ identical glyph, so hammering the hotkey is
-- | idempotent): already banked ⇒ just re-park `identity`; otherwise append an
-- | anonymous preset. `content` is `patchText s` (the same authored slice `AskSource`
-- | answers — playhead-independent, so playback doesn't perturb it). Then persist.
captureNow :: forall m. MonadAff m => H.HalogenM State Action Slots Output m Unit
captureNow = do
  s <- H.get
  let text = patchText s
  case indexOfContent text s.presets of
    Just _ -> H.modify_ _ { identity = Just text }
    Nothing -> do
      -- named for its machine and the time until renamed: a rebus never
      -- labels a library (docs/kb/plans/the-deck.md)
      at <- liftEffect Browser.stamp
      H.modify_ \st -> st
        { presets = st.presets <> [ newPreset text (Just (machineName st.material <> " · " <> at)) ]
        , identity = Just text
        }
  persistAll

-- | The text of kept thing `i` in the browser's list.
keptText :: State -> Int -> Maybe String
keptText s i = _.content <$> s.presets !! i

-- | The named presets as the library manager lists them.
namedPatches :: Array Preset -> Array { name :: String, text :: String }
namedPatches = mapMaybe \p -> (\name -> { name, text: p.content }) <$> p.name

-- | Recall a kept patch one of the four ways: as saved, or keeping the live
-- | key (the gesture: cells are scale degrees, so the riff re-voices); and
-- | running, or with every generator paused (`SetFrozen`, deferred like the
-- | freeze button, so both runtimes pause on the same step).
recallWith :: forall m. MonadAff m => String -> Browser.Recall -> H.HalogenM State Action Slots Output m Unit
recallWith text r = do
  s0 <- H.get
  if s0.sounding == Rig then do
    -- on the rig too, on the same step as here (it was the page's alone, so
    -- the rig played on the old patch); in key, the patch the gesture makes
    let patch = if r.inKey then patchText (recallGestureText text s0) else text
    enqueue (RI.RecallPatch patch)
    adoptFeel [ RI.RecallPatch text ]
    H.modify_ _ { identity = Just text }
  else
    H.modify_ \s -> (if r.inKey then recallGestureText text s else recallText text s) { identity = Just text }
  st <- H.get
  when (st.genFrozen /= r.frozen) (enqueue (RI.SetFrozen r.frozen))
  -- a patch keeps its padlocks: one from before them follows its routes
  for_ (parsePatch text) \p -> sendLocks p.locks
  persistAll

-- | Ask the rig to lock exactly these inputs (`odonus $ lock grid`), changing
-- | only what differs; the stage's `odonus/locks` comes back to set `locks`.
-- | Nothing without the rig: the web has no routes to hold off.
sendLocks :: forall m. MonadAff m => Route.Locks -> H.HalogenM State Action Slots Output m Unit
sendLocks want = do
  st <- H.get
  for_ st.binnacle \bin -> for_ [ Route.OdonusGrid, Route.OdonusOut ] \i ->
    when (elem i want /= elem i st.locks) $ liftEffect $ Transport.send (Binnacle.socket bin)
      ("tidal odonus $ " <> (if elem i want then "lock " else "unlock ") <> inputWord i)
  where
  inputWord = case _ of
    Route.OdonusGrid -> "grid"
    Route.OdonusOut -> "out"

-- | Recall preset `i`: apply its patch text PHASE-PRESERVING (`recallText`, exactly
-- | as RecallScene) so a live change flows on without a playhead jump, and park the
-- | chip on the preset's text (glyph SOLID; ghosts on later divergence).
recallPreset :: forall m. MonadAff m => Int -> H.HalogenM State Action Slots Output m Unit
recallPreset i = do
  st <- H.get
  for_ (st.presets !! i) \p -> recallWith p.content { frozen: st.genFrozen, inKey: false }

-- | The identity-chip view Odonus reports to the shell's status board: the glyph of
-- | the parked patch + whether the live patch has diverged from it (edited away).
-- | `Nothing` when nothing is parked. `patchText` excludes the playhead/seed, so a
-- | running-but-unedited patch stays SOLID.
chipViewOf :: State -> Maybe G.ChipView
chipViewOf s = case s.identity of
  Nothing -> Nothing
  Just text -> Just { glyph: G.glyphOf text, diverged: patchText s /= text }

-- | Run the action, then persist the live patch — except for the high-frequency
-- | / non-authoring actions (the clock tick, the river frame, a knob DRAG in
-- | flight, MIDI readiness, and Initialize itself, which has just restored).
-- | DragEnd is NOT excluded, so a knob edit persists once it settles.
handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action Slots Output m Unit
handleAction a = do
  -- The frame tick keeps the clock in state only while something drawn needs it
  -- (see Frame), so anything else that reads it (a tap's debounce, a logbook
  -- mark, a capture, a gesture's tag) gets it fresh first. Not the ticks
  -- themselves, and not a drag in flight, which writes state on every move.
  case a of
    Frame -> pure unit
    Step _ -> pure unit
    DragMove _ -> pure unit
    Initialize -> pure unit
    _ -> freshClock
  -- the Twister's sixteen rotaries are the grid's cells: a line has none to turn
  overLine <- H.gets \s -> s.material == Line
  case a of
    TwisterMsg _ | overLine -> pure unit
    _ -> dispatch a
  case a of
    Frame -> pure unit
    Step _ -> pure unit
    DragMove _ -> pure unit
    MidiReady _ -> pure unit
    Initialize -> pure unit
    _ -> persistAll
  -- Off the rig, keep the patterns' samples coming (any action may have
  -- changed a pattern, and a step may have used up what is held).
  case a of
    Frame -> pure unit
    DragMove _ -> pure unit
    _ -> keepSampled

-- | A stage frame about the harmony routes or what they resolved to.
stageAbout :: String -> Boolean
stageAbout msg = isJust (Feeds.readFeeds msg) || isJust (Feeds.readRoutes msg) || isJust (Feeds.readLocks msg)
  || isJust (StageCopy.table OStage.stagePrefix msg)

-- | Odonus's two patterns as they stand: what a sample reads.
patternsNow :: State -> Patterns
patternsNow st = odoPatterns st.odo

-- | Off the rig, the sample for `step`: the rig's, if held for the patterns
-- | as they stand; with no patterns, the one that needs no Tidal.
sampleFor :: State -> Int -> Maybe RI.Input
sampleFor st step =
  let p = patternsNow st
  in if Samples.hasPatterns p then Samples.sampleAt (Samples.keyOf p) step st.samples
     else Just (Samples.localSample p)

-- | Off the rig, keep samples of the patterns ahead of the next step: ask the
-- | rig for the next window when the patterns change or what is held runs
-- | short. Stopped, take the next step's sample now, so what the page shows
-- | (the key strip) is what playing would start from.
keepSampled :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
keepSampled = do
  st <- H.get
  -- asked for whoever plays: on the rig too, to name the progression ahead
  -- (View.Progression); applied below only when this page plays itself
  do
    let
      p = patternsNow st
      key = Samples.keyOf p
      step = st.nextModelStep
      asked = case st.sampleAsked of
        Just a -> a.key == key && a.from <= step && step + Samples.window.margin < a.from + Samples.window.count
        Nothing -> false
    when (Samples.hasPatterns p && not (Samples.reaches key step st.samples) && not asked) do
      for_ st.binnacle \bin -> liftEffect $ Transport.send (Binnacle.socket bin) (Samples.requestLine p step)
      H.modify_ _ { sampleAsked = Just { key, from: step } }
    when (st.sounding == Silent) $ for_ (sampleFor st step) \i -> do
      let enc = encodeInput i
      when (Just enc /= st.lastSample) do
        enqueue i
        H.modify_ _ { lastSample = Just enc }

-- | Persist the live working patch (this browser) and the presets (Amphora).
persistAll :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
persistAll = do
  s <- H.modify \st -> st { presets = withWords st.presets }
  liftEffect (Store.saveLive (storeOf s.material) (patchText s))
  for_ s.shelf \shelf -> do
    kept <- liftEffect (Library.put shelf s.presets)
    H.modify_ _ { presets = kept }
  publishPatches

-- | Bring the stage's copy of the named presets up to date (StageCopy): a
-- | write per new or changed one, a delete per one this page had that is
-- | gone. Nothing until the stage has answered this connect's subscribe.
publishPatches :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
publishPatches = do
  st <- H.get
  for_ st.stagePatches \seen -> for_ st.binnacle \bin -> do
    let now = OStage.bankPatches st.presets
    unless (Map.isEmpty now) do
      liftEffect $ for_ (StageCopy.lines OStage.stagePrefix seen now) (Transport.send (Binnacle.socket bin))
      H.modify_ _ { stagePatches = Just now }

-- | Persist the captured clip harvest to the SHARED library store (#27) — separate
-- | from the Odonus patch envelope, so a clip is pickable in Vetula and beyond.
persistClips :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
persistClips = do
  s <- H.get
  case s.clipsKept of
    Just kept -> do
      clips <- liftEffect (ClipsKept.save kept s.clips)
      H.modify_ _ { clips = clips }
    Nothing -> liftEffect (ClipStore.saveClips s.clips)

-- | What a clip cut from over a ground says of it, beside the chords its
-- | context already holds: the progression's name in Vetula (`ground:`), if
-- | it is still one kept there, and how many steps into the progression the
-- | clip begins (`ground-step:`, sixteen to the bar), so the chords can be
-- | laid under its notes again. The step is counted back from now at the
-- | present tempo, so it is right to within a step, and wrong if the tempo
-- | changed or the heads were started from the top since.
groundTags :: State -> Number -> Array String
groundTags st from = case st.odo.line of
  Just l | not (null l.ground) ->
    let
      pcs = map (map (\n -> ((n `mod` 12) + 12) `mod` 12))
      named = find (\g -> pcs (filter (not <<< null) (parseProgression g.source)) == l.ground) st.grounds
      period = 16 * max 1 l.every * length l.ground
      back = round ((st.nowMicros - from) / 1.0e6 * st.clockTempo / 60.0 / gridCfg.stepBeats)
      step = (((l.tick - back) `mod` period) + period) `mod` period
    in
      maybe [] (\g -> [ "ground:" <> g.name ]) named <> [ "ground-step:" <> show step ]
  _ -> []

-- | Whether the rig has a voice for this machine, to be told things and
-- | asked for them. Odonus: yes. Melichthys: not yet.
rigHosts :: State -> Boolean
rigHosts st = st.material == Grid

-- | The machine's name, as it labels what it keeps, and its word in keys.
machineName :: Material -> String
machineName = case _ of
  Grid -> "Odonus"
  Line -> "Melichthys"

machineSlug :: Material -> String
machineSlug = case _ of
  Grid -> "odonus"
  Line -> "melichthys"

-- | Web only: take from Vetula what this page follows (`Harmony.Channel`),
-- | as the rig's feeds would give it. Its key feeds the grid, through the
-- | same `feedInputs` the rig's `odonus/feeds` go through; its chord, when
-- | followed, is the output's chord, as the rig's sample of a pattern sets it
-- | (`SetSampled`). Following nothing gives both back to Odonus's own.
followVetula :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
followVetula = do
  st <- H.get
  let
    key = st.vetulaHeard >>= \h -> hush (Route.parseKey h.key)
    new = { grid: if st.follow == Channel.FollowOff then Route.Unfed else maybe Route.Unfed Route.FeedKey key, out: Route.Unfed }
    chord = case st.follow, st.vetulaHeard of
      Channel.FollowChord, Just h | not (Array.null h.chord) -> Just h.chord
      _, _ -> Nothing
  for_ (Route.feedInputs st.feedsSeen new) enqueue
  when (chord /= st.chordSent) $
    enqueue (RI.SetSampled chord Nothing Nothing Nothing Nothing Nothing)
  H.modify_ _ { feedsSeen = new, chordSent = chord }

-- | The name a page keeps its choice under.
followPage :: Material -> String
followPage = case _ of
  Grid -> "odonus"
  Line -> "melichthys"

storeOf :: Material -> Store.Keys
storeOf = case _ of
  Grid -> Store.odonusKeys
  Line -> Store.melichthysKeys

dispatch :: forall m. MonadAff m => Action -> H.HalogenM State Action Slots Output m Unit
dispatch = case _ of
  Initialize -> do
    material <- H.gets _.material
    let store = storeOf material
    -- web: follow a Vetula open in this browser, if this page was asked to
    when Web.onTheWeb do
      f <- liftEffect (Channel.loadFollow (followPage material))
      H.modify_ _ { follow = f }
      { emitter: heardE, listener: heardL } <- liftEffect HS.create
      _ <- H.subscribe heardE
      liftEffect do
        Channel.listen (HS.notify heardL <<< HeardVetula)
        Channel.ask
    -- Announce the opening stage so the shell can write a COMPLETE URL from a cold
    -- start (`#{slug}/{stage}`, not the bare `#{slug}`). Without this the address
    -- bar under-specifies until you touch a stage tab — still a valid route, since
    -- an empty stage path means "leave the stage alone", but not a link that
    -- reopens what you were actually looking at.
    H.gets _.stage >>= \stg -> H.raise (StageChanged (stagePath stg))
    -- Connect to the rig. Binnacle's clock free-runs at 120 until the
    -- Link anchor arrives, then phase-locks — so Triggerfish runs solo
    -- without the rig, and joins the ensemble the moment it's up.
    bin <- liftEffect $ Binnacle.connect { url: Web.rigUrl rigUrl, tempo: 120.0 }
    -- Follow the rig: an `odonus` line evaluated elsewhere (Limulus) is applied
    -- by the BEAM voice, which broadcasts its tick-tagged gestures; queue them
    -- here like our own so both runtimes apply them on the same step.
    { emitter: rigE, listener: rigL } <- liftEffect HS.create
    _ <- H.subscribe rigE
    -- Only as Odonus: the rig has no voice for Melichthys yet, so that page
    -- takes the rig's clock and neither hears Odonus's frames nor sends any.
    when (material == Grid) do
      liftEffect $ Binnacle.onAppMessage bin (HS.notify rigL <<< RigFrame)
      -- The harmony feeds the rig resolved (`odonus/feeds`), on every connect.
      liftEffect $ Binnacle.onOpen bin (Transport.send (Binnacle.socket bin) Feeds.subscribeLine)
    -- The lookahead scheduler drives both model advance and audio.
    { emitter: stepE, listener: stepL } <- liftEffect HS.create
    _ <- H.subscribe stepE
    _ <- liftEffect $ Scheduler.startGrid (Binnacle.clock bin) gridCfg \tick ->
      HS.notify stepL (Step tick)
    -- A separate ~30fps ticker scrolls the river smoothly.
    frameE <- frameTimer
    _ <- H.subscribe frameE
    -- Web MIDI out: on the rig; never on the web, which plays the Geode
    -- synths alone (AC, 2026-12-14)
    unless Web.onTheWeb openMidi
    H.modify_ _ { timekeeper = Just bin, binnacle = if material == Grid then Just bin else Nothing }
    when (material == Line) (handleAction ReadGrounds)
    -- Restore the live working patch (Lepidoptera text; unparseable / absent
    -- storage falls back to defaults). The presets are what Amphora keeps
    -- (`Triggerfish.Library`): this browser's copy at once, Amphora's when it
    -- answers or changes elsewhere. The first time, they start from what this
    -- browser kept before and the old `odonus-scene` collection.
    unisonMask <- liftEffect (Store.loadUnison store)
    H.modify_ _ { unisonMask = unisonMask }
    msaved <- liftEffect (Store.loadAll store)
    for_ msaved \sv -> H.modify_ (loadText sv.live)
    { emitter: libE, listener: libL } <- liftEffect HS.create
    _ <- H.subscribe (LibraryChanged <$ libE)
    let oldScenes = if material == Grid then map (\it -> newPreset it.payload (Just it.name)) <$> Amphora.fetchCollection "odonus-scene" else pure []
    opened <- liftEffect $ Library.open (presetDoc (machineSlug material) oldScenes) (maybe [] _.presets msaved) (HS.notify libL unit)
    H.modify_ _ { presets = withWords opened.items, shelf = Just opened.shelf }
    -- Cold-start read of the routing table. The shell OWNS it and pushes it
    -- down via SetRouting; this only covers the window before its first
    -- broadcast, so a solo-mounted Odonus is routed from the first tick.
    mroute <- liftEffect RStore.load
    for_ mroute \t -> H.modify_ _ { routing = t }
    -- A table saved in another tab (the dashboard's router) reaches a page
    -- that stands alone through storage; the rig is told at once.
    { emitter: routeE, listener: routeL } <- liftEffect HS.create
    _ <- H.subscribe routeE
    liftEffect $ RStore.onChange (HS.notify routeL RoutingStored)
    -- Restore the shared MIDI clip library (#27) — captured anywhere, pickable here.
    -- Kept in Amphora too, so another browser's clips arrive and the rig can
    -- fetch one by its hash.
    { emitter: clipsE, listener: clipsL } <- liftEffect HS.create
    _ <- H.subscribe clipsE
    openedClips <- liftEffect (ClipsKept.open (HS.notify clipsL ClipsChanged))
    H.modify_ _ { clips = openedClips.clips, clipsKept = Just openedClips.kept }
    -- Calibration tables for any poly instrument, likewise in the background and
    -- likewise non-fatal. Missing tables are LOUD rather than silent: without
    -- them the four Saich voices differ by up to 16 cents at the same voltage,
    -- so a note migrating between oscillators shifts pitch — which is precisely
    -- the artefact voice allocation is meant not to introduce.
    void $ H.fork do
      calRes <- liftAff (attempt (Amphora.fetchCollection "vco-calibrations"))
      case calRes of
        Left _ ->
          H.modify_ _ { polyNote = Just "Amphora unreachable — poly voices uncorrected" }
        Right items -> do
          let tables = Poly.tablesFor (polyLabels RM.Saich <> polyLabels RM.Rings) items
              missing = filter isNothing tables
              wanted = length tables
          H.modify_ _
            { vcoTables = items
            , polyNote =
                if null missing then Nothing
                else Just (show (length missing) <> " of " <> show wanted
                  <> " poly calibration tables missing — those voices uncorrected")
            }
          -- the rig's ES-9 lines carry their tables, so tell it again now
          pushRouting
  Step tick -> do
    st <- H.get
    -- The model steps on every scheduler tick, a 16th note; Odonus's clock and
    -- each head's speed decide which of those a head steps on (Reef.Odonus).
    -- CO-SIM: advance the model whenever the machine is armed (Local OR Rig), not
    -- just Local — otherwise Atlantis mode freezes the display. `tick.index` is
    -- Link-absolute (ceil beat/stepBeats), so the frontend's modelStep matches the
    -- rig's step and the co-simulation stays byte-identical (same inputs are
    -- broadcast). MIDI emission below stays Local-only; the BEAM sounds in Rig mode.
    when (st.sounding /= Silent) do
      let
        modelStep = tick.index
        -- LOCKSTEP (P4c): apply any tick-tagged inputs whose step has arrived
        -- BEFORE the model steps — exactly as reef_voice's drain does on the BEAM,
        -- so a deferred gesture lands on the same step on both runtimes. `<=` (not
        -- `==`) self-heals: an input tagged while the transport was stopped applies
        -- on the first step after it resumes; drained entries drop from `pending`.
        due = filter (\p -> p.step <= modelStep) st.pending
        stillPending = filter (\p -> p.step > modelStep) st.pending
        -- HARMONY: then the chord overlay follows Odonus's Tidal harmony pattern,
        -- if it has one, as Littorina reads it at this step's cycle position
        -- (a quarter-beat a step, four beats a cycle) — the same call
        -- reef_voice makes on the BEAM.
        -- The harmony and scale patterns are read by the rig, never here
        -- (docs/kb/plans/gpl-boundary-review.md): it samples them and sends the
        -- result as a tick-tagged SetSampled among `due`. In Solo nothing reads
        -- them, and Odonus plays its own scale.
        -- Solo: the rig's sample of the patterns for this step, when it
        -- changed (Triggerfish.Odonus.Samples); in Atlantis it arrives in `due`.
        sampled = if st.sounding == Local then sampleFor st modelStep else Nothing
        sampledEnc = encodeInput <$> sampled
        fresh = case sampled of
          Just i | sampledEnc /= st.lastSample -> [ i ]
          _ -> []
        sim0 = RI.applyInputs (map _.input due <> fresh)
                 { odo: st.odo, gen: st.gen, spread: st.genSpread, bias: st.genBias, seed: st.genSeed, frozen: st.genFrozen }
        -- The randomisation matrix fires BEFORE the heads read, so any mutated
        -- value is what plays this step. Each source drifts one notch at a time.
        g = Gen.runGen
              { gen: sim0.gen, spread: sim0.spread, bias: sim0.bias
              , odo: sim0.odo, seed: sim0.seed, frozen: sim0.frozen }
        o1 = g.odo
        -- Heads the generator just silenced (HEADS source) get a note-off below,
        -- so a glide note can't stick on a voice that's now muted.
        muteOf o h = maybe true _.mute (o.heads !! h)
        newlyMuted = filter (\h -> not (muteOf st.odo h) && muteOf g.odo h) (range 0 3)
        r = M.stepEmit o1
        msPerBeat = 60000.0 / max 30.0 st.clockTempo
        -- One model step in ms (a 1× head's note spacing at this STEP LENGTH).
        stepMs = gridCfg.stepBeats * msPerBeat
        -- Swing: lag the off-beat (odd) model steps by a fraction of a step, so
        -- the grid breathes instead of being metronomic. Applied to the audible
        -- onset (and the scope), not the model advance.
        swingMs = if modelStep `mod` 2 == 1 then st.swing * stepMs else 0.0
        -- ABSOLUTE onset (performance.now ms) for this step's notes: schedule at the
        -- fire time itself, not now+delay, so render-pipeline latency isn't added.
        emitAtMs = tick.firePerfMs + swingMs
        -- Accent the beat (every 4th model step) so it isn't dead-flat.
        accent = if modelStep `mod` 4 == 0 then 14 else 0
        -- A non-glide note's length scales with this head's note-spacing (so it
        -- breathes with the tempo / step length) rather than a fixed blip.
        -- A note lasts one step of its head's clock, times its LENGTH and the
        -- gate %: the same function the BEAM renders with.
        gateMsFor f = Render.gateMs r.odo stepMs f
        -- Where inside the step a note falls: a head faster than the clock fires
        -- several notes in one step, each at its own tick (Reef.Odonus.headTicks).
        subMs f = Render.subOffsetMs stepMs f
        -- Velocity: the cell's own base + beat accent + seeded humanise
        -- (±velHumanize). Drawn from the same PRNG as the generators, threaded on
        -- after Gen, so per-cell VEL authoring sets the contour the groove rides.
        velStep acc f =
          let { u, seed } = Marbles.nextRand acc.seed
              hum = round ((u - 0.5) * 2.0 * toNumber st.velHumanize)
              v = clamp 1 127 (f.vel + accent + hum)
          in { items: acc.items <> [ { f, v } ], seed }
        velied = foldl velStep { items: [], seed: g.seed } r.fired
        firedV = velied.items
      -- SOLO: the page plays its own notes, through the same articulation the
      -- rig plays (Reef.Articulation): legato, slides, ratchets and the Rample
      -- as one instrument, down Web MIDI only, never an interface
      -- (docs/kb/plans/hardware-through-the-rig.md). In Rig (Atlantis) mode
      -- the BEAM sounds and the page only mirrors the model; while a REPLAY
      -- loop runs, replay owns the out. The Geode legs, below, are the
      -- page's own in either mode.
      when (st.sounding == Local && isNothing st.playing) do
        let
          solo = RO.soloRouting st.outs st.routing (map RM.SOdonusHead [ 0, 1, 2, 3 ])
          reaches fv = not (null st.outs) && maybe false (not <<< null) (solo.voices !! fv.f.headIdx)
          toMidi = filter reaches firedV
        unless (null st.outs) do
          let
            played = Art.playStep solo
              { odo: r.odo, stepMs, nowMs: emitAtMs, polys: st.soloPolys, held: st.headNote
              , sounding: st.soloSounding, newlyMuted, notes: map (\fv -> { fired: fv.f, velocity: fv.v }) toMidi }
          _ <- liftEffect $ RO.sendAllAt st.outs emitAtMs played.sends
          H.modify_ _ { soloPolys = played.polys, soloSounding = played.sounding }
      -- GEODE legs: the page's own in either mode (the rig has no wire for them
      -- and drops them), so they sound in Solo and in Atlantis alike. Played
      -- from the same fired notes the page co-simulates in lockstep with the rig.
      when (st.sounding /= Silent && isNothing st.playing) $
        liftEffect $ for_ firedV \fv ->
          geodeNote st.routing (emitAtMs + subMs fv.f) (gateMsFor fv.f) fv.v (join (st.headNote !! fv.f.headIdx)) fv.f
      -- Melichthys: each chord of the ground, held on its strings (an Opal,
      -- `Instruments.Melichthys`) from the step it comes into force until
      -- the next one does. The page's own synth, so in either mode.
      when (st.sounding /= Silent && isNothing st.playing) do
        for_ o1.line \l -> do
          let span = 16 * max 1 l.every
          when (st.strings && not (null l.ground) && l.tick `mod` span == 0) $ liftEffect do
            now <- Time.perfNow
            for_ (Melichthys.padOf (fromMaybe [] r.odo.chord)) \note ->
              Geode.play (Instruments.machineName Instruments.Melichthys)
                { note, velocity: 56, delayMs: emitAtMs - now, durMs: toNumber span * stepMs * 0.97 }
      let
        -- A glide note stays held (its pitch); a gated note auto-ends.
        nextNote f = if f.glide then Just f.pitch else Nothing
        newHeadNote = foldl
          (\arr f -> fromMaybe arr (updateAt f.headIdx (nextNote f) arr))
          st.headNote r.fired
        -- Clear the held-note slots of voices the generator just muted.
        clearedHeadNote = foldl (\arr h -> fromMaybe arr (updateAt h Nothing arr)) newHeadNote newlyMuted
        -- Built from `firedV` (not `r.fired`) so the capture carries velocity and
        -- gate length too — REPLAY re-emits these faithfully. The scope ignores them.
        captured = map (\fv -> { pitch: fv.f.pitch, headIdx: fv.f.headIdx
                            , fireUnixMicros: tick.fireUnixMicros + (swingMs + subMs fv.f) * 1000.0
                            , vel: fv.v, gateMs: gateMsFor fv.f }) firedV
      H.modify_ \s -> s
        { odo = r.odo, notes = captured <> s.notes, headNote = clearedHeadNote
        -- Performance logbook (#151): the same fresh notes accumulate, unpruned,
        -- into the always-on capture (chunked + retention-bounded). Frontend-only.
        -- Paused while a REPLAY loop runs, so replay-time silent gen doesn't pollute
        -- the log.
        , logbook = if isJust s.playing then s.logbook
                    else Logbook.logAppend (tick.fireUnixMicros) captured s.logbook
        -- LOCKSTEP (P4c, Option 2): the model seed advances ONLY via runGen (g.seed),
        -- NOT via the velocity-humanise draws (velied.seed). Humanise still reads the
        -- seed to jitter velocity, but must not perturb the shared generative stream —
        -- otherwise the frontend's seed would diverge from the rig's (which does no
        -- humanise), and the co-simulation would drift. Expression stays local; the
        -- model stays byte-identical to reef_engine.stepTick on the BEAM.
        , genSeed = g.seed
        -- Write back the gen-config / pad any DUE inputs mutated (a no-op unless a
        -- gen gesture was synced this step), and drop the drained pending entries.
        , gen = sim0.gen, genSpread = sim0.spread, genBias = sim0.bias, genFrozen = sim0.frozen
        , pending = stillPending
        , lastSample = if null captured then st.lastSample else sampledEnc
        -- LOCKSTEP (P5): the state written back here (odo/gen/genSeed) is exactly
        -- what the NEXT model step will consume, and that step is modelStep + 1. A
        -- Push reads this to stamp the handoff (reef-sim-at), so the BEAM plays the
        -- pushed state on the same absolute step the frontend will — no phase flam.
        , nextModelStep = modelStep + 1 }
      -- a recalled patch's feel, which the page keeps beside the model
      adoptFeel (map _.input due)
      -- playing here, the page sends the rig what it played, for the record
      -- buffer (the rig records its own voice when it plays Odonus)
      when (st.sounding == Local && st.rigLoops) $
        for_ (RL.recordLine "odonus" identity captured) rigSend
  Frame -> do
    paintTwister
    st <- H.get
    case st.timekeeper of
      Just bin -> do
        -- (the three sends below are the rig's Odonus voice's: `rigHosts`)
        -- Connect-time rig reconcile (once, hidden): fire a global `hush` on the
        -- first Frame — by now (~one frame after connect) the WS is open, whereas
        -- an inline send right after connect would race the handshake and drop
        -- (Binnacle's send no-ops on a not-open socket). Clears voices orphaned by
        -- a previous session; a fresh load has nothing armed, so the rig should be
        -- silent, and arming re-pushes. Keeps the "user never tracks rig state" MISU
        -- promise across a frontend reload.
        when (rigHosts st && not st.reconciled) do
          liftEffect $ Transport.send (Binnacle.socket bin) "hush"
          H.modify_ _ { reconciled = true }
        -- A run starts and stops with the transport (Capture.Runs): the
        -- Review surface draws only time inside runs. The rig keeps them too,
        -- for a page that opens later.
        let playingNow = st.sounding /= Silent
        when (playingNow /= Runs.running st.logbook.runs) do
          at <- liftEffect $ Clock.unixMicrosNow (Binnacle.clock bin)
          H.modify_ \s -> s { logbook = s.logbook { runs = (if playingNow then Runs.startRun else Runs.stopRun) at s.logbook.runs } }
          when (rigHosts st) $ liftEffect $ Transport.send (Binnacle.socket bin) (RL.runLine "odonus" playingNow)
        -- ask the rig for the marks and loops it keeps (RigLoops): every two
        -- seconds until it answers (a request sent before the socket opens is
        -- lost), then every five, so a page sees a rig that restarted
        do
          ms <- liftEffect Time.perfNow
          when (rigHosts st && ms - st.rigAsked > (if st.rigLoops then 5000.0 else 2000.0)) do
            liftEffect $ Transport.send (Binnacle.socket bin) RL.syncLine
            H.modify_ _ { rigAsked = ms }
        now <- liftEffect $ Clock.unixMicrosNow (Binnacle.clock bin)
        r <- liftEffect $ Clock.read (Binnacle.clock bin)
        -- Written only while something drawn needs it: every write re-renders the
        -- whole grid, and at 30 a second, idle, that was most of this page's CPU.
        -- What is drawn from the clock: the rig loops' playhead on REVIEW, and the
        -- river, which moves only while a note or a mark is still inside its
        -- window. REPLAY runs from here, so it keeps the clock current too. Other
        -- readers take it fresh (`freshClock`, in handleAction).
        --
        -- The tempo is the shell's (its tempo widget reads its own clock), and
        -- under Link the tempo is nudged nearly every frame, so on PERFORM a
        -- clock change redrew the whole page some 30 times a second for
        -- nothing seen (2026-10-05, AC: the tab's CPU).
        let inWindow at = now - at < windowMicros || st.nowMicros - at < windowMicros
            clockShown = st.stage == Review
            moved = clockShown && (r.tempo /= st.clockTempo || r.locked /= st.clockLocked
                || floor r.beat /= floor st.clockBeat)
              || not (null st.notes) || isJust st.playing
              || any RL.looping st.logbook.marks
              || any (inWindow <<< _.atMicros) st.logbook.marks
        -- the Geode effects that sync (Magnetite) follow the clock's tempo
        liftEffect (Geode.followTempo r.tempo)
        when moved $ H.modify_ \s -> s
          { nowMicros = now
          , clockTempo = r.tempo
          , clockLocked = r.locked
          , clockBeat = r.beat
          , notes = filter (\n -> (now - n.fireUnixMicros) < windowMicros) s.notes
          }
        driveReplay
      Nothing -> pure unit
    -- Report the identity chip up to the shell's status board, but only when it
    -- actually changed (this fires ~30×/s) — capture/recall/divergence all land here.
    s2 <- H.get
    let cv = chipViewOf s2
    when (cv /= s2.lastChip) do
      H.modify_ _ { lastChip = cv }
      H.raise (IdentityChanged cv)
  MidiReady outs -> do
    H.modify_ _ { outs = outs }
    -- a saved IAC bus this browser no longer has: moved to the one it has
    healed <- liftEffect (RStore.heal (RO.portNames outs))
    for_ healed \t -> H.modify_ _ { routing = t }
    pushRouting
  ClipsChanged -> do
    st <- H.get
    for_ st.clipsKept \kept -> do
      clips <- liftEffect (ClipsKept.read kept)
      H.modify_ _ { clips = clips }
  RoutingStored -> do
    mroute <- liftEffect RStore.load
    for_ mroute \t -> H.modify_ _ { routing = t }
    pushRouting
  -- A move made on the rig (`odonus $ ...`, Reef.Move): its gestures arrive
  -- tagged for the step the BEAM voice applies them on, and join `pending`, as
  -- `enqueue` does for ours, so the Step loop applies them on that same step and
  -- the panel shows what is playing. Only while the rig is what's sounding.
  -- A Review cue from Limulus (`odonus $ mark`, `odonus $ loop 2`, `loop off`):
  -- what the Review surface's own controls do. A loop opens the Review surface.
  -- The marks and loops the rig keeps (RigLoops): this surface draws them,
  -- and takes its own loop off, since the rig plays them now. A mark it has
  -- not met (made from Limulus, or by ◆ a moment ago) takes what Odonus is
  -- doing now; one from before this page opened has no patch to show.
  RigFrame msg | RL.readClear "odonus" msg ->
    H.modify_ _ { logbook = Logbook.emptyLog, playing = Nothing, contextOpen = false, codeOpen = false }
  RigFrame msg | isJust (Str.stripPrefix (Str.Pattern "loops-notes ") msg) -> do
    freshClock
    st <- H.get
    for_ (RL.readNotes "odonus" (rigClock st) msg) \r ->
      H.modify_ \s -> s { logbook = RL.seedNotes r s.logbook }
  RigFrame msg | Just rig <- RL.readLoops "odonus" msg -> do
    freshClock
    st <- H.get
    when (isJust st.playing) hushReplayVoices
    let clock = rigClock st
        r = RL.reconcile clock rig st.logbook.marks
    H.modify_ \s -> s { rigLoops = true, playing = Nothing, logbook = s.logbook { marks = r.marks } }
    -- the first word from the rig: ask it for what was played before this page
    unless st.rigLoops $ rigSend (RL.notesLine "odonus")
    for_ r.fresh \rm -> do
      s <- H.get
      let recent = s.nowMicros - rm.us < 2.0e6
          m = { atMicros: RL.microsOf clock rm.beat, beat: rm.beat
              , from: RL.microsOf clock rm.from, to: RL.microsOf clock rm.to
              , patch: if recent then patchText s else ""
              , now: if recent then nowText s else ""
              , sounding: if recent then Just (soundingOf s) else Nothing
              , rig: [], tempo: s.clockTempo, n: rm.n, id: rm.id
              , loop: if rm.playing then rm.start else Nothing }
      H.modify_ _ { logbook = s.logbook { marks = RL.insertMark m s.logbook.marks } }
      when recent $ H.raise (Marked m.atMicros)
    -- a loop from Limulus opens the Review surface, as the page's own did
    st2 <- H.get
    when (any RL.looping st2.logbook.marks && not (any RL.looping st.logbook.marks) && st2.stage /= Review)
      (handleAction (SetStage Review))
  -- The harmony feeds, resolved on the rig. Playing on the rig, its voice's
  -- moves carry them here as reef-inputs; otherwise this page plays (or will
  -- push) Odonus itself, so it takes the same inputs the rig voice would.
  -- The rig's samples of the patterns, asked for by keepSampled.
  RigFrame msg | Just s <- Samples.readSamples msg -> H.modify_ _ { samples = s }
  -- The routes as written come in the same frames; a mark keeps them.
  RigFrame msg | stageAbout msg -> do
    -- the stage's whole table, on subscribing: it gets any of our named
    -- presets it lacks or holds stale
    for_ (StageCopy.table OStage.stagePrefix msg) \held -> do
      H.modify_ \s -> s { stagePatches = Just (StageCopy.ours held (OStage.bankPatches s.presets)) }
      publishPatches
    for_ (Feeds.readRoutes msg) \r -> H.modify_ _ { routesText = r }
    for_ (Feeds.readLocks msg) \l -> H.modify_ _ { locks = l }
    for_ (Feeds.readFeeds msg) \new -> do
      st <- H.get
      when (st.sounding /= Rig) $
        for_ (Route.feedInputs st.feedsSeen new) enqueue
      H.modify_ _ { feedsSeen = new }
  -- Hushed on the rig: its voice is gone, so an octave or degree pattern it
  -- was sampling ends here; OCT and DEGREE stay where the pattern left them.
  RigFrame msg | msg == "hushed" || msg == "hushed odonus" ->
    H.modify_ \s -> s { odo = M.setDegreePattern Nothing (M.setOctavePattern Nothing s.odo) }
  -- Another browser changed the presets (or this one's change was kept on
  -- top of theirs): show them, and the stage follows.
  LibraryChanged -> do
    st <- H.get
    for_ st.shelf \shelf -> do
      items <- liftEffect (Library.current shelf)
      H.modify_ _ { presets = withWords items, undoDelete = Nothing }
    publishPatches
  RigFrame msg -> for_ (Str.stripPrefix (Str.Pattern "reef-input ") msg) \json ->
    case decodeTagged json of
      Left _ -> liftEffect $ Console.warn ("Odonus: a reef-input from the rig did not decode: " <> take 120 json)
      Right t -> do
        st <- H.get
        -- a patch an `odonus $ "<a b>"` line recalls: the drawer marks it, and a
        -- page not on the rig shows it at once (on the rig it lands on its step)
        case t.input of
          RI.RecallPatch txt -> do
            H.modify_ _ { identity = Just txt }
            when (st.sounding /= Rig) $ H.modify_ (recallText txt)
          _ -> pure unit
        when (st.sounding == Rig) do
          when (t.tick < st.nextModelStep) $ liftEffect $ Console.warn
            ("Odonus: a rig move for step " <> show t.tick <> " arrived at step "
              <> show st.nextModelStep <> "; applied late, so this page may drift from the rig")
          H.modify_ \s -> s { pending = s.pending <> [ { step: t.tick, input: t.input } ] }
  -- MidiFighter Twister, layer 0: the 16 encoders map 1:1 onto the 16 cells.
  -- ROTATE sets the ACTIVE grid's field for that cell — scaled from 0..127 into
  -- the field's range and pushed through the SAME Set* input a trackpad drag
  -- emits, so it defers + broadcasts (lockstep P4c) identically. PUSH on an
  -- encoder of the top two rows SELECTS the active grid. Decoding and the
  -- press-nudge guard are Helm's; what arrives here is already a gesture.
  TwisterMsg msg -> case msg of
    HelmTwister.Turn k d2 -> do
      H.modify_ \s -> s { twisterHeard = Map.insert (HelmTwister.knobCC k) d2 s.twisterHeard }
      let idx = k.index
      case k.layer of
        -- Layer 0: the 16 cells (value + boolean grids) + the Notes-pane MACRO.
        0 -> do
          st <- H.get
          case st.twisterField of
            -- Value grids: 0..127 → the field's range → the same Set* input the knob emits.
            FNote -> valueRotary (CellNote idx) 0 M.knobMax d2
            FLen -> valueRotary (CellDur idx) 1 8 d2
            FRatchet -> valueRotary (CellRatchet idx) 1 8 d2
            FVel -> valueRotary (CellVel idx) 1 127 d2
            -- Boolean grids: right (≥64) = on, left = off. Fire the existing TOGGLE
            -- only when the cell disagrees, giving absolute on/off from a toggle input.
            FGate -> for_ (st.odo.cells !! idx) \c -> when (c.gate /= (d2 >= 64)) (twisterApply (RI.ToggleGate idx))
            FSkip -> for_ (st.odo.cells !! idx) \c -> when (c.skip /= (d2 >= 64)) (twisterApply (RI.ToggleSkip idx))
            FGlide -> for_ (st.odo.cells !! idx) \c -> when (c.glide /= (d2 >= 64)) (twisterApply (RI.ToggleGlide idx))
            -- Macro pane: the 16 rotaries drive the Notes-pane globals, not the cells.
            FMacro -> twisterMacro idx d2 st
        -- Layer 1: each ROW is a voice (head 0..3); the four columns are pattern /
        -- euclid-k / euclid-n / transpose. Pushes here are unmapped for now.
        1 -> twisterVoice idx d2
        _ -> pure unit
    HelmTwister.Press k -> do
      -- The push nudged the encoder and the guard swallowed the nudge, so the
      -- device now sits a click or two from its ring: forget what was written
      -- and the next frame puts it back.
      H.modify_ \s -> s { twisterLit = Map.delete (HelmTwister.knobCC k) s.twisterLit
                         , twisterHeard = Map.delete (HelmTwister.knobCC k) s.twisterHeard }
      when (k.layer == 0) $
        for_ (twisterFieldForPush k.index) \fld -> H.modify_ _ { twisterField = fld }
    _ -> pure unit
  TwisterListening unlisten -> H.modify_ \s -> s { midiSession = s.midiSession { unlisten = unlisten } }
  TwisterOut out -> do
    H.modify_ _ { twisterOut = Just out, twisterLit = Map.empty }
    paintTwister
  -- Cell edits — deferred + broadcast (lockstep P4c) so they land on the same
  -- model step on both runtimes.
  ToggleGlide i -> enqueue (RI.ToggleGlide i)
  ToggleGate i -> enqueue (RI.ToggleGate i)
  ToggleSkip i -> enqueue (RI.ToggleSkip i)
  SetAllNotes v -> enqueue (RI.SetAllNotes v)
  -- A card's buttons: every cell at once, as plain absolute cell edits, read
  -- against the model with the edits still pending applied, so a toggle is
  -- sent only where the cell would otherwise be wrong.
  -- Debounced, as FREEZE is: a doubled dispatch would roll twice and toggle
  -- the booleans back against the first roll's stale read.
  Shortcut sc -> do
    st <- H.get
    unless (tapBounced "shortcut" st) do
      H.modify_ (markTap "shortcut")
      inputs <- liftEffect (shortcutInputs sc (effectiveSim st).odo)
      for_ inputs enqueue
  -- SeedMelody THREADS the shared seed, so deferred-on-both is mandatory: applied
  -- a step apart the two PRNGs would desync permanently. (Reef.Gen.seedMelody
  -- ignores its harmony-PC arg, so RI.SeedMelody == the old inline call.)
  SeedMelody -> enqueue RI.SeedMelody
  -- A FORM is a KNOWN line where MELODY is a random one, so it needs no PRNG:
  -- the figure is resolved against the live model here and travels as one
  -- absolute `SetNotes`, which replays identically on the rig without the
  -- BEAM having to carry the library.
  StampForm ix -> do
    st <- H.get
    let notes = Forms.stampForm ix st.odo
    H.modify_ _ { stamped = map (\f -> { form: f.name, patternIx: maybe 0 _.patternIx (st.odo.heads !! 0), notes }) (Forms.formLibrary !! ix) }
    enqueue (RI.SetNotes notes)
  -- LOCKSTEP (P4c): head mute + activation-matrix are DEFERRED, not applied now —
  -- enqueued for a near-future step and broadcast to the rig so both runtimes flip
  -- the head on the same step (no flam through the edit). The note-off + held-slot
  -- clearing that the immediate handlers used to do is now done by the Step loop's
  -- `newlyMuted` path when the deferred mute actually lands (it compares the
  -- pre-step odo to the post-gen odo, so a manual mute is caught there too).
  ToggleHeadMute h -> enqueue (RI.ToggleHeadMute h)
  SetHeadMask mask -> enqueue (RI.SetHeadMask mask)
  -- Head gestures — deferred + broadcast (lockstep P4c).
  CyclePattern h -> enqueue (RI.CyclePattern h)
  SetHeadDir h d -> enqueue (RI.SetHeadDir h d)
  -- Click-radios / clickers: same deferred-broadcast lockstep path as SetHeadDir.
  -- Absolute sets (the model clamps), so replaying the value on the rig is idempotent.
  SetHeadSpeed h ix -> enqueue (RI.SetHeadSpeedIx h ix)
  SetHeadClock h c -> enqueue (RI.SetHeadClock h c)
  -- Relative nudges, so a burst of clicks accumulates even while the edit is
  -- buffered for the rig (an absolute current±1 would re-read the stale value).
  NudgeHeadPulses h d -> enqueue (RI.NudgeHeadPulses h d)
  NudgeHeadSteps h d -> enqueue (RI.NudgeHeadEuclidSteps h d)
  -- Click a voice's Euclid ring to select it; arrows then edit it (Selene's idiom,
  -- now the shared one). Selecting is local-only — it changes what you're pointing
  -- at, not what the rig plays, so it never goes near the lockstep queue.
  SelectEuclid h -> H.modify_ \s -> s { selEuclid = Just h }
  -- The ring lost focus — a click anywhere outside it, which should read as
  -- "nothing is selected" rather than leaving a lit ring that no longer takes the
  -- arrow keys. Guarded on the head index so a late blur from the ring you just
  -- LEFT can't clear the ring you just arrived at.
  DeselectEuclid h -> H.modify_ \s ->
    if s.selEuclid == Just h then s { selEuclid = Nothing } else s
  -- An arrow on the focused ring. The shared widget turns the keystroke into ONE
  -- signed axis edit, which then rides the existing relative inputs — so a burst of
  -- arrow presses accumulates correctly while the edits are buffered for the rig,
  -- exactly as the corner clickers did.
  EuclidKey ev -> do
    s <- H.get
    for_ s.selEuclid \h ->
      for_ (Euclid.dirOf (KE.key ev)) \dir ->
        for_ (s.odo.heads !! h) \hd -> do
          liftEffect (preventDefault (KE.toEvent ev))
          let cur = { beats: hd.pulses, steps: hd.esteps, rotation: hd.rotation }
              d = Euclid.stepOf Playheads.euclidBounds dir (KE.shiftKey ev) cur
          when (d.amount /= 0) $ enqueue $ case d.axis of
            Euclid.Beats -> RI.NudgeHeadPulses h d.amount
            Euclid.Steps -> RI.NudgeHeadEuclidSteps h d.amount
            Euclid.Turn -> RI.NudgeHeadEuclidRotation h d.amount
  -- UNISON copies the groups lit beneath it; all of them is the old unison.
  UnifyHeads h -> do
    st <- H.get
    -- over a line only direction, speed and interval are a head's own: the
    -- reading, the rhythm and the clock are the line's
    let mask = if st.material == Line then st.unisonMask `Bits.and` 38 else st.unisonMask
    when (mask /= 0) $
      enqueue (RI.UnifyHeadsFrom h mask)
  -- A new line, its seed drawn here and sent as its number, so the rig (when
  -- it has a voice for this) draws the same one on the same step.
  DrawLine bars -> do
    seed <- liftEffect (randomInt 1 99999)
    enqueue (RI.DrawLine seed bars)
    H.modify_ _ { entriesMoved = false }
  SetLineWave w control v -> enqueue (RI.SetLineWave (w * 8 + control) v)
  ReadGrounds -> do
    kept <- liftEffect (Library.peek "triggerfish/vetula/progressions" (hush <<< readJSON))
    H.modify_ _ { grounds = filter _.kept kept }
    -- and the strings the ground's chords are held on
    synths <- liftEffect Instruments.load
    let with = Instruments.ensure Instruments.Melichthys synths
    when (length with /= length synths) $ liftEffect (Synth.save with *> Geode.refresh)
  ToggleStrings -> do
    st <- H.get
    when st.strings (liftEffect (hushStrings st))
    H.modify_ _ { strings = not st.strings }
  ToggleGroundList -> do
    handleAction ReadGrounds
    H.modify_ \s -> s { groundOpen = not s.groundOpen }
  PickGround name -> do
    handleAction ReadGrounds
    H.modify_ _ { groundOpen = false }
    st <- H.get
    let picked = find (\g -> g.name == name) st.grounds
        chords = maybe [] (\g -> filter (not <<< null) (parseProgression g.source)) picked
    -- the line's scale becomes the progression's key, as Vetula labelled it
    -- (a label is what the player called it: the chords may stray from it)
    for_ (picked >>= \g -> parseKeyLabel g.keyLabel) \k -> do
      let want = modeIntervals k.mode
      enqueue (RI.SetRoot k.tonic)
      for_ (filter (\iv -> elem iv want /= elem iv st.odo.scaleIvls) (range 1 11)) \iv ->
        enqueue (RI.ToggleScaleNote (k.tonic + iv))
    enqueue (RI.SetLineGround (Melichthys.flatOf (map (map (\n -> ((n `mod` 12) + 12) `mod` 12)) chords)))
  SetLineEvery bars -> enqueue (RI.SetLineEvery bars)
  RestartLine -> do
    enqueue RI.RestartLine
    H.modify_ _ { entriesMoved = false }
  SetHeadRestart h v -> enqueue (RI.SetHeadRestart h v)
  SetHeadInvert h v -> enqueue (RI.SetHeadInvert h v)
  ToggleUnisonGroup bit -> do
    st <- H.get
    unless (tapBounced "unison" st) do
      let m = if (st.unisonMask `div` bit) `mod` 2 == 1 then st.unisonMask - bit else st.unisonMask + bit
      H.modify_ (markTap "unison" >>> _ { unisonMask = m })
      liftEffect (Store.saveUnison (storeOf st.material) m)
  ToggleVoicesModal -> do
    st <- H.get
    unless (tapBounced "voicesModal" st) $
      H.modify_ (markTap "voicesModal" >>> \s -> s { voicesOpen = not s.voicesOpen })
  ToggleSoundModal -> do
    st <- H.get
    unless (tapBounced "soundModal" st) do
      unless st.soundOpen readSoundLib
      H.modify_ (markTap "soundModal" >>> \s -> s { soundOpen = not s.soundOpen })
  HeadPreset h value -> do
    st <- H.get
    let
      heads = Sound.headSounds st.soundCurious st.routing st.soundLib.synths st.soundLib.presets
      chosen = do
        hs <- Array.index heads h
        synth <- hs.synth
        i <- Str.indexOf (Str.Pattern ":") value
        let key = Str.take i value
            name = Str.drop (i + 1) value
        g <- Array.find (\x -> firmwareKey x.engine == key && Array.any (\p -> p.name == name) x.presets) hs.groups
        p <- Array.find (\x -> x.name == name) g.presets
        let snd = Presets.presetSound p
        pure case hs.part of
          -- a part moves to the sound's engine (a part of `obsidian-parts`
          -- is offered only Obsidian's, so it stays)
          Just n -> Instruments.useEngineSound synth n g.engine snd st.soundLib.synths
          Nothing -> Instruments.useSound synth Nothing snd st.soundLib.synths
    for_ chosen \xs -> do
      liftEffect (Synth.save xs *> Geode.refresh)
      readSoundLib
  RevealCalcite -> H.modify_ _ { soundCurious = true }
  HeardVetula h -> do
    H.modify_ _ { vetulaHeard = Just h }
    followVetula
  SetFollow f -> do
    material <- H.gets _.material
    liftEffect (Channel.saveFollow (followPage material) f)
    H.modify_ _ { follow = f }
    followVetula
  PlayHere hs -> do
    st <- H.get
    let
      synths = Instruments.ensure Instruments.Odonus st.soundLib.synths
      here = RM.DGeode { synth: Instruments.machineName Instruments.Odonus }
      move t h =
        let
          src = RM.SOdonusHead h
          others = map (\l -> if l.dest == here then l { on = true } else l { on = false }) (RM.legsFor t src)
          legs = if Array.any (\l -> l.dest == here) others then others else Array.snoc others (RM.newLeg src here)
        in RM.setLegs src legs t
      tbl = Array.foldl move st.routing hs
    when (Array.length synths /= Array.length st.soundLib.synths) $
      liftEffect (Synth.save synths *> Geode.refresh)
    liftEffect (RStore.save tbl)
    H.modify_ _ { routing = tbl }
    pushRouting
    readSoundLib
  SetVoicesText t -> do
    st <- H.get
    unless (tapBounced "voices" st) do
      H.modify_ (markTap "voices")
      enqueue (RI.SetVoices t)
  SetUnisonMask m -> do
    st <- H.modify _ { unisonMask = m }
    liftEffect (Store.saveUnison (storeOf st.material) m)
  PhaseShift d -> enqueue (RI.NudgeOffsets d)
  CycleScaleType dir -> enqueue (RI.CycleScaleType dir)
  -- The Select widget picks a preset by NAME; jump straight to it by driving the
  -- existing relative CycleScaleType input. `cur`/`tgt` use the same fromMaybe(-1)
  -- rule cycleScaleType uses internally, so the delta lands exactly on target even
  -- from a custom (unrecognised) scale.
  PickScale name -> do
    st <- H.get
    let names = map _.name scaleTypes
        cur = fromMaybe (-1) (findIndex (\n -> n == M.scaleTypeName st.odo) names)
        tgt = fromMaybe cur (findIndex (\n -> n == name) names)
    when (tgt /= cur) $ enqueue (RI.CycleScaleType (tgt - cur))
  ToggleDist -> enqueue RI.ToggleDistribution
  -- Quantizer gestures — deferred + broadcast (lockstep P4c).
  SetRoot pc -> enqueue (RI.SetRoot pc)
  -- null quantisation at the output (AC): each note snaps to itself
  SetOutChromatic on -> enqueue (RI.SetOutScale (if on then Just "chromatic" else Nothing) 0)
  -- The rig owns the route table, so this asks it, as Vetula's toggles do;
  -- the pane redraws from the table the rig sends back.
  Unroute i -> do
    st <- H.get
    for_ st.binnacle \bin -> liftEffect $ Transport.send (Binnacle.socket bin)
      ("tidal route $ " <> Route.inputName i <> " <- none")
  -- through the rig, as a line is: one way to lock, one check
  ToggleLock i -> do
    st <- H.get
    sendLocks (if elem i st.locks then filter (_ /= i) st.locks else st.locks <> [ i ])
  SetOctave n -> enqueue (RI.SetOctaveShift n)
  SetDegShift n -> enqueue (RI.SetDegShift n)
  ToggleScaleNote pc -> enqueue (RI.ToggleScaleNote pc)
  -- Performance logbook (#151): flag / drop a good bit, or purge the whole log.
  -- With the rig, it makes the mark and numbers it; it comes back in a loops
  -- frame, and takes what Odonus is doing then (RigFrame).
  MarkNow -> do
    s <- H.get
    if s.rigLoops then rigSend (RL.cueLine "odonus" "mark")
    else do
      let rb = Logbook.regionBounds s.clockTempo s.nowMicros s.clockBeat
          m = { atMicros: s.nowMicros, beat: s.clockBeat, from: rb.from, to: rb.to, patch: patchText s, now: nowText s, sounding: Just (soundingOf s), rig: [], tempo: s.clockTempo, n: 0, id: RL.nextId s.logbook.marks, loop: Nothing }
          lb = Logbook.pushMark m s.logbook
      H.modify_ _ { logbook = lb { marks = RL.renumber lb.marks } }
      H.raise (Marked m.atMicros)
  DeleteMark i -> do
    s <- H.get
    if s.rigLoops then for_ (s.logbook.marks !! i) \m -> rigSend (RL.deleteLine "odonus" m.n)
    else H.modify_ _ { logbook = let lb = Logbook.deleteMark i s.logbook in lb { marks = RL.renumber lb.marks } }
  -- With the rig, clear its record buffer too; it says so to every page
  -- (loops-clear), and this one clears then.
  ClearLog -> do
    s <- H.get
    if s.rigLoops then rigSend (RL.cueLine "odonus" "clear")
    else do
      when (isJust s.playing) hushReplayVoices
      H.modify_ _ { logbook = Logbook.emptyLog, playing = Nothing }
  -- Resizing the surface is NOT a transport or session action (AC, 2026-08-06).
  -- It used to be: leaving REPLAY wiped the logbook, on the theory that the buffer
  -- was a per-visit scratchpad. But the generator never stopped, ◆ mark should work
  -- either way, and silently discarding the take on a VIEW change is exactly the
  -- incoherence the rename fixes. The logbook now survives; only the region PREVIEW
  -- stops, because its stop control lives on the surface being collapsed.
  SetStage v -> do
    st <- H.get
    when (st.stage == Review && v == Perform) hushReplayVoices
    H.raise (StageChanged (stagePath v))
    H.modify_ \s -> s
      { stage = v
      , playing = if v == Review then s.playing else Nothing
      , regionDrag = if v == Review then s.regionDrag else Nothing
      , contextOpen = if v == Review then s.contextOpen else false
      }

  -- REPLAY (#151, R2b): start looping the one-bar region around mark i. The Frame
  -- loop (driveReplay) schedules each iteration; StopPlay ends it.
  PlayRegion i -> startRegion i
  -- Stop the loop AND cut anything already sounding: the windowed scheduler
  -- leaves at most one lookahead of notes queued, and all-notes-off silences a
  -- note mid-ring, so stop is instant. With the rig, stop the loop the card
  -- is on.
  StopPlay -> do
    st <- H.get
    if st.rigLoops then for_ (RL.focus st.logbook.marks) \m -> rigSend (RL.cueLine "odonus" ("loop " <> show m.n <> " hush"))
    else do
      hushReplayVoices
      H.modify_ _ { playing = Nothing }
  -- REPLAY region drag (#151, R2c): grab a band's edge (resize) or body (slide).
  -- The pointer maps straight to a recording time via padNorm over the timeline.
  DismissCard mid -> H.modify_ _ { cardShut = Just mid }
  RegionDown i edge cx cy -> do
    sid <- setupRegionDrag
    st <- H.get
    grab <- liftEffect $ pointerMicros st cx cy
    for_ (st.logbook.marks !! i) \m ->
      H.modify_ _ { regionDrag = Just
        { markIdx: i, edge, grabMicros: grab, startFrom: m.from, startTo: m.to, moved: false }
      , dragSub = Just sid }
  RegionMove cx cy -> do
    st <- H.get
    for_ st.cutSel \_ -> do
      cur <- liftEffect $ pointerMicros st cx cy
      H.modify_ \s -> s { cutSel = map (_ { to = cur }) s.cutSel }
    for_ st.regionDrag \rd -> do
      cur <- liftEffect $ pointerMicros st cx cy
      -- A body grab only becomes a slide past a small threshold, so a click (with
      -- a stray pixel of jitter) still plays; edge grabs resize from the first move.
      let ax = timelineBounds st
          past = abs (ax.toFrac cur - ax.toFrac rd.grabMicros) > 0.005
      when (rd.moved || rd.edge /= EdgeBody || past) do
        let minLen = 60.0e6 / max 30.0 st.clockTempo   -- ≥ one beat
            -- a slide moves along the surface as drawn, so across a seam it
            -- steps over the pause or cut rather than jumping by real time;
            -- the window keeps its real length, which is the loop's, and is
            -- kept off seams (Runs.offSeams)
            slid = ax.fromFrac (ax.toFrac rd.startFrom + ax.toFrac cur - ax.toFrac rd.grabMicros)
            bounds = case rd.edge of
              EdgeFrom -> { from: min (rd.startTo - minLen) cur, to: rd.startTo }
              EdgeTo -> { from: rd.startFrom, to: max (rd.startFrom + minLen) cur }
              EdgeBody -> Runs.offSeams ax { from: slid, to: slid + (rd.startTo - rd.startFrom) }
        H.modify_ \s -> Logbook.applyBounds rd.markIdx bounds (s { regionDrag = map (_ { moved = true }) s.regionDrag })
  RegionUp -> do
    st <- H.get
    for_ st.dragSub H.unsubscribe
    -- a cut's drag ends: the rig cuts the stretch (stopping at marks' windows)
    -- and sends every page the record buffer again
    for_ st.cutSel \sel -> do
      when (abs (sel.to - sel.from) > (timelineBounds st).span * 0.003) $
        rigSend (RL.cutLine "odonus" (rigClock st) sel.from sel.to)
      H.modify_ _ { cutting = false, cutSel = Nothing }
    for_ st.regionDrag \rd ->
      case rd.edge, rd.moved of
        -- A bare click on the body plays the region; a resize/slide is finalized
        -- by snapping its edges to the beat grid so a freehand drag stays musical.
        -- (a band whose card was put away only brings the card back)
        EdgeBody, false
          | map _.id (st.logbook.marks !! rd.markIdx) == st.cardShut -> H.modify_ _ { cardShut = Nothing }
          | otherwise -> startRegion rd.markIdx
        _, _ -> for_ (st.logbook.marks !! rd.markIdx) \m -> do
          let snapped = { from: Logbook.snapMicrosToBeat st.clockTempo m m.from
                        , to: Logbook.snapMicrosToBeat st.clockTempo m m.to }
          H.modify_ (Logbook.applyBounds rd.markIdx snapped)
          -- the rig's window is the one that plays
          when st.rigLoops $ rigSend (RL.windowLine "odonus" (rigClock st) (m { from = snapped.from, to = snapped.to }))
    H.modify_ _ { regionDrag = Nothing, dragSub = Nothing }
  ArmCut -> H.modify_ \s -> s { cutting = not s.cutting, cutSel = Nothing }
  CutDown cx cy -> do
    sid <- setupRegionDrag
    st <- H.get
    at <- liftEffect $ pointerMicros st cx cy
    H.modify_ _ { cutSel = Just { from: at, to: at }, dragSub = Just sid }
  TrimLog -> rigSend (RL.cueLine "odonus" "trim")
  UndoLog -> rigSend (RL.cueLine "odonus" "undo")
  -- Keep a captured good bit as a named preset: a mark's stored patch is a
  -- preset's text (same Lepidoptera form), so the loop graduates into a
  -- recallable (as saved / in key #150), draggable preset. Named by its key.
  SaveMarkScene i -> H.modify_ \s -> case s.logbook.marks !! i of
    Just m ->
      let nm = case harmonicSummary m.patch of
                 Just h -> "loop · " <> h.root <> " " <> h.scale
                 Nothing -> "loop " <> show (i + 1)
      in s { presets = withWords (s.presets <> [ newPreset m.patch (Just nm) ]) }
    Nothing -> s
  -- Lift a mark's region out as a captured clip (#27): copy its notes, rebased to
  -- zero, into a shared-library `MidiClip` with metadata populated cheaply from the
  -- capturing patch (key/scale → tags/key/context, tempo → bpm, machine → source).
  -- Full fidelity is preserved (headIdx/vel/gate); lossy projections are deferred to
  -- playback. Persisted to the SHARED store, so it's pickable in Vetula and beyond.
  SaveMarkClip i -> do
    st <- H.get
    for_ (st.logbook.marks !! i) \m -> do
      -- Named by its chord rebus, as Vetula's progressions are by theirs: a
      -- name it alone wears. "clip · C minor" was every clip in C minor, and
      -- the key is in `key` already.
      let hsum = harmonicSummary m.patch
          slug = machineSlug st.material
          evs = materializeRegion m.from m.to st.logbook
          nm = if null evs then "clip " <> show (length st.clips + 1)
               else (G.chordGlyph (map _.notes (Clips.onsetGroups evs))).alias
          clip =
            { id: slug <> "-" <> show m.atMicros
            , events: evs
            , lenMicros: m.to - m.from
            , heads: Clips.headCount evs
            , capturedMicros: st.nowMicros
            , source: slug
            , name: nm
            , tags: (case hsum of
                Just h -> [ slug, h.root, h.scale ]
                Nothing -> [ slug ]) <> groundTags st m.from
            , notes: ""
            , bpm: Just st.clockTempo
            , key: map (\h -> h.root <> " " <> h.scale) hsum
            , context: Just m.patch
            }
      H.modify_ \s -> s { clips = [ clip ] <> s.clips }
      persistClips
  PlayClip i -> startClip i
  -- Rename a captured clip in place (commits on blur); persist to the shared store.
  RenameClip i nm -> do
    H.modify_ \s -> s { clips = fromMaybe s.clips (modifyAt i (_ { name = nm }) s.clips) }
    persistClips
  DeleteClip i -> do
    hushReplayVoices
    H.modify_ \s -> s { clips = fromMaybe s.clips (deleteAt i s.clips)
                      , playing = case s.playing of
                          Just p | p.source == FromClip i -> Nothing
                          _ -> s.playing }
    persistClips
  ToggleContext -> H.modify_ \s -> s { contextOpen = not s.contextOpen }
  ToggleCode -> H.modify_ \s -> s { codeOpen = not s.codeOpen }
  MarkToLimulus i -> do
    st <- H.get
    for_ (st.logbook.marks !! i) \m -> for_ st.binnacle \bin ->
      liftEffect $ Transport.send (Binnacle.socket bin)
        ("stage-paste odonus/mark " <> CaptureView.markCode "odonus" (\k -> asCode k.patch k.now) m)
  SetZoom z -> H.modify_ _ { zoom = z }
  -- Odonus's clock is part of the model, so it goes the tick-tagged input way
  -- like any other edit, and the BEAM applies it on the same step.
  SetOdoClock ix -> enqueue (RI.SetOdoClock ix)
  KnobDown target startVal -> do
    -- the drift limit's handles slide sideways; every knob and number drags up
    sid <- setupDrag case target of
      VelFloor -> true
      VelCeiling -> true
      _ -> false
    H.modify_ _ { dragging = Just { target, startY: 0, startVal, curVal: startVal }, dragSub = Just sid }
  DragMove clientY -> do
    st <- H.get
    case st.dragging of
      Just drag
        | drag.startY == 0 ->
            H.modify_ _ { dragging = Just drag { startY = clientY } }
        | otherwise -> do
            let
              -- cell.note is a raw knob now (0 .. knobMax); the pipeline equal-maps
              -- it over the scale, so the range is fixed, not the set cardinality.
              r = case drag.target of
                    CellNote _ -> { lo: 0, hi: M.knobMax }
                    _ -> targetRange drag.target
              delta = round (toNumber (drag.startY - clientY) * toNumber (r.hi - r.lo) / 140.0)
              newVal = clamp r.lo r.hi (drag.startVal + delta)
            -- Apply locally for responsive knob feel; remember the live value so
            -- DragEnd can broadcast the settled value to the rig (lockstep P4c).
            case drag.target of
              GenRate kind -> H.modify_ \s -> s { gen = setRate kind newVal s.gen }
              GenAmt kind -> H.modify_ \s -> s { gen = setAmt kind newVal s.gen }
              SwingAmt -> H.modify_ \s -> s { swing = toNumber newVal / 100.0 }
              VelHuman -> H.modify_ \s -> s { velHumanize = newVal }
              _ -> H.modify_ \s -> s { odo = applyTarget drag.target newVal s.odo }
            H.modify_ \s -> s { dragging = map (_ { curVal = newVal }) s.dragging }
      _ -> pure unit
  DragEnd -> do
    st <- H.get
    case st.dragSub of
      Just sid -> H.unsubscribe sid
      Nothing -> pure unit
    -- Sync the settled knob value on release (lockstep P4c): a Set* input for the
    -- final value, deferred + broadcast so the rig jumps to the same value on the
    -- same step. Skipped for a bare click (no drag). SWING is the exception: it's
    -- expression (never a tick-tagged model input, so targetToInput returns Nothing)
    -- but it DOES shift the audible onset, so the rig must know it to render the same
    -- groove — it rides its own `reef-swing` verb (like reef-steplen), sent
    -- immediately on release, not deferred. Humanise stays fully local (velocity only,
    -- undetectable in timing).
    for_ st.dragging \drag ->
      when (drag.startY /= 0) case drag.target of
        SwingAmt -> sendSwing st
        HeadEntry h -> do
          enqueue (RI.SetHeadEntry h drag.curVal)
          H.modify_ _ { entriesMoved = true }
        _ -> for_ (targetToInput drag.target drag.curVal) enqueue
    H.modify_ _ { dragging = Nothing, dragSub = Nothing }
  ToggleGen kind -> do
    -- Same double-dispatch guard as the panels: a flip-toggle would cancel itself
    -- if the 30fps re-render replays the click, so debounce per source. On the real
    -- click, DEFER + broadcast (lockstep P4c) — gen config drives generation, so it
    -- must flip on the same step on both runtimes.
    st <- H.get
    let k = "g:" <> genLabel kind
    unless (tapBounced k st) do
      H.modify_ (markTap k)
      enqueue (RI.ToggleGen kind)
  -- Freeze / thaw ALL generation. Deferred-on-both like ToggleGen (so both runtimes
  -- pause on the same step); debounced against the 30fps re-render double-dispatch.
  -- The generator config is untouched — freezing only gates runGen — so you can
  -- freeze a moment you like and save it before it drifts.
  ToggleFreeze -> do
    st <- H.get
    unless (tapBounced "freeze" st) do
      H.modify_ (markTap "freeze")
      enqueue (RI.SetFrozen (not st.genFrozen))
  MarblesPad cx cy btns ->
    -- Wired to mousedown + mousemove; act only while the button is held.
    -- X = BIAS (peak's horizontal position in the histogram, low→high notes);
    -- Y = SPREAD, inverted so up = wider.
    when (btns == 1) do
      { x, y } <- liftEffect $ Pointer.padNorm marblesPadId cx cy
      H.modify_ \s -> s { genBias = x, genSpread = 1.0 - y }
  -- MarblesRoll threads the seed → deferred-on-both (as SeedMelody / ChordRoll).
  MarblesRoll -> enqueue RI.RollAllNotes
  -- Pin the PRNG seed to a known value for reproducible golden takes. Local only —
  -- the next Push hands the fixed seed to the rig, so both start from the same
  -- point. Do it while stopped, then Push, then record.
  ReseedTo n -> H.modify_ \s -> s { genSeed = Marbles.seedFrom n }
  -- The header always collapses, the tab always expands. Each is idempotent
  -- AND debounced per-label: a single click double-dispatches (one direct, one
  -- via the eval queue) with a re-render between, so the 2nd event lands on the
  -- swapped element and would otherwise undo the 1st. `panelBounced` drops a
  -- same-label toggle within 120ms (the doubled events are near-instant;
  -- deliberate re-clicks are slower).
  CollapsePanel label -> H.modify_ \s ->
    if tapBounced label s then s
    else (markTap label s)
      { collapsed = if elem label s.collapsed then s.collapsed else s.collapsed <> [ label ] }
  ExpandPanel label -> H.modify_ \s ->
    if tapBounced label s then s
    else (markTap label s) { collapsed = filter (_ /= label) s.collapsed }
  PushToRig -> do
    -- The lockstep HANDOFF (P4d): serialize the WHOLE SimState — Odonus + gen
    -- config + Marbles pad + seed — with the shared reef codec and push it over
    -- the already-open rig WebSocket. The BEAM's reef_voice decodes it with the
    -- SAME codec (Reef.Protocol.decodeSim) and co-simulates from this exact state,
    -- generation and seed included, clock-locked to the same Link beat. Carrying
    -- the seed is what keeps the two runtimes' generative matrices bit-identical.
    st <- H.get
    -- LOCKSTEP (P5): stamp the handoff with the absolute model step this snapshot
    -- is the state FOR — `nextModelStep`, the step the frontend's next Step loop
    -- will emit from exactly this `odo`/`gen`/`genSeed`. The BEAM installs the state
    -- but holds it until that same step (start_sim_at_json sets last_step = N-1), so
    -- both runtimes play the pushed state on the SAME absolute step. That kills the
    -- old flam: `reef-sim` let the BEAM snap to ITS current step (~a model-step / up
    -- to a beat away from the frontend's), which sounded as an echo after every Push.
    -- Carry the model-step LENGTH in the handoff too (`reef-sim-at <step> <beats>
    -- <json>`): `nextModelStep` is numbered in model steps (0.25 × stepDiv beats),
    -- so the BEAM must install that same grid to interpret the step index. Setting
    -- step length and hold-step atomically here means NO follow-up `reef-steplen`
    -- (which would reset the voice's last_step and undo the phase alignment).
    -- where the heads go, before they start: the routing table, resolved
    pushRouting
    for_ st.binnacle \bin ->
      liftEffect $ Transport.send (Binnacle.socket bin)
        ("reef-sim-at " <> show st.nextModelStep <> " " <> show gridCfg.stepBeats <> " "
           <> encodeSim
                { odo: st.odo, gen: st.gen, spread: st.genSpread, bias: st.genBias, seed: st.genSeed, frozen: st.genFrozen })
    -- A fresh voice starts with swing 0, so re-assert the current swing (its own
    -- verb, no last_step reset — safe right after the handoff).
    sendSwing st


-- | REPLAY loop driver (#151, R2b), run each Frame. A WINDOWED scheduler: each
-- | frame it queues only the notes falling in the short lookahead window ahead of
-- | the scheduling watermark — NOT a whole loop iteration at once. So StopPlay
-- | leaves at most `replayLookaheadMs` of notes queued (and StopPlay also sends
-- | all-notes-off), rather than a full loop that keeps sounding. Each note is a
-- | self-contained scheduleNoteAtMs (auto note-off). Also advances the 0..1
-- | playhead for the view. No-op when idle.
driveReplay :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
driveReplay = do
  st <- H.get
  case st.playing of
    Nothing -> pure unit
    Just ps -> do
      nowMs <- liftEffect Time.perfNow
      let
        loopLenMs = max 1.0 (ps.lenMicros / 1000.0)
        horizon = nowMs + replayLookaheadMs
      -- Queue each note's NEXT occurrence after the watermark, if it lands inside
      -- the window. The loop repeats every loopLenMs, so an event at phase `off`
      -- (its rebased time) sounds at loopStartMs + off + k·loopLenMs; pick the
      -- first k past the watermark. Windows are one frame wide (≪ a loop), so ≤
      -- one hit per event. `ps.events` are rebased to [0, lenMicros).
      liftEffect $ for_ ps.events \e -> do
        let
          off = e.fireUnixMicros / 1000.0
          k = ceil ((ps.scheduledUntilMs - ps.loopStartMs - off) / loopLenMs)
          atMs = ps.loopStartMs + off + toNumber k * loopLenMs
        -- REPLAY fans out exactly as live play does, so a looped phrase drives
        -- the same envelopes and doubles the same way the take did.
        when (atMs > ps.scheduledUntilMs && atMs <= horizon) $
          void $ RO.fanNoteAt st.outs st.routing (RM.SOdonusHead e.headIdx)
            { note: e.pitch, velocity: e.vel, atMs, durMs: e.gateMs }
      H.modify_ \s -> case s.playing of
        Just p ->
          let
            elapsed = nowMs - p.loopStartMs
            frac = (elapsed - toNumber (floor (elapsed / loopLenMs)) * loopLenMs) / loopLenMs
          in s { playing = Just p { scheduledUntilMs = max p.scheduledUntilMs horizon
                                  , playheadFrac = max 0.0 (min 1.0 frac) } }
        Nothing -> s

-- | Bring the clock in state up to now, for an action that reads it. The frame
-- | tick no longer keeps it current while nothing drawn needs it.
freshClock :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
freshClock = do
  st <- H.get
  for_ st.timekeeper \bin -> do
    now <- liftEffect $ Clock.unixMicrosNow (Binnacle.clock bin)
    r <- liftEffect $ Clock.read (Binnacle.clock bin)
    H.modify_ _ { nowMicros = now, clockTempo = r.tempo, clockLocked = r.locked, clockBeat = r.beat }

-- | Let go of a chord the strings are holding.
hushStrings :: State -> Effect Unit
hushStrings _ = Geode.silenceSynth (Instruments.machineName Instruments.Melichthys)

-- | All-notes-off (CC 123) on the four Odonus head channels — cuts any note the
-- | REPLAY loop left ringing, so StopPlay / leaving REPLAY is instantly silent.
hushReplayVoices :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
hushReplayVoices = do
  st <- H.get
  -- CC 123 on every channel any head is routed to. A hush that reached only the
  -- port a head used to hardcode would leave its other legs ringing.
  liftEffect $ for_ (range 0 3) \h ->
    for_ (RO.resolveLegs st.outs st.routing (RM.SOdonusHead h)) \r -> case r.wire, r.out of
      Just w, Just o -> Midi.sendCC o { channel: w.channel - 1, controller: 123, value: 0 }
      _, _ -> pure unit

-- | Start looping the region stored on mark `i` (shared by PlayRegion and a bare
-- | click at the end of a region drag).
startRegion :: forall o m. MonadAff m => Int -> H.HalogenM State Action Slots o m Unit
startRegion i = do
  st <- H.get
  -- with the rig, a click starts its loop of the mark, or stops it
  if st.rigLoops then for_ (st.logbook.marks !! i) \m ->
    rigSend (RL.cueLine "odonus" (if RL.looping m then "loop " <> show m.n <> " hush" else "loop " <> show m.n))
  else for_ (st.logbook.marks !! i) \m -> do
    nowMs <- liftEffect Time.perfNow
    -- Watermark starts a hair before the origin so a phase-0 note (off == 0) is
    -- included on the first frame rather than falling on the strict `>` boundary.
    H.modify_ _ { playing = Just
      { source: FromRegion i
      , events: materializeRegion m.from m.to st.logbook, lenMicros: m.to - m.from
      , fromMicros: m.from, toMicros: m.to
      , loopStartMs: nowMs, scheduledUntilMs: nowMs - 1.0, playheadFrac: 0.0 } }

-- | A line to the rig, if this page has one.
rigSend :: forall o m. MonadAff m => String -> H.HalogenM State Action Slots o m Unit
rigSend line = do
  st <- H.get
  for_ st.binnacle \bin -> liftEffect $ Transport.send (Binnacle.socket bin) line

-- | Now, in the surface's µs (Unix, here) and in Link beats.
rigClock :: State -> RL.Clock
rigClock st = { micros: st.nowMicros, beat: st.clockBeat, tempo: st.clockTempo }

-- | Start auditioning captured clip `i` — same looping scheduler as a region,
-- | but the notes come from the clip (already rebased) and it isn't on the
-- | timeline, so nothing highlights there.
startClip :: forall o m. MonadAff m => Int -> H.HalogenM State Action Slots o m Unit
startClip i = do
  st <- H.get
  for_ (st.clips !! i) \c -> do
    nowMs <- liftEffect Time.perfNow
    H.modify_ _ { playing = Just
      { source: FromClip i
      , events: c.events, lenMicros: c.lenMicros
      , fromMicros: 0.0, toMicros: c.lenMicros
      , loopStartMs: nowMs, scheduledUntilMs: nowMs - 1.0, playheadFrac: 0.0 } }

-- | The timeline's earliest-note origin and total span — the SAME formula the
-- | Replay view uses to lay notes out, so pointer↔time round-trips exactly.
timelineBounds :: State -> Axis
timelineBounds st = CaptureView.bounds st.zoom st.logbook

-- | The pointer's recording-time position: its normalised X within the timeline
-- | element mapped over the timeline span.
pointerMicros :: State -> Int -> Int -> Effect Number
pointerMicros st cx cy = do
  { x } <- Pointer.padNorm replayTimelineId cx cy
  pure ((timelineBounds st).fromFrac x)

-- | The captured notes falling inside a [from,to] window, copied out and rebased
-- | so the earliest is at 0 — a self-contained loop body (the replay scheduler
-- | and a captured clip both read this form).
materializeRegion :: Number -> Number -> Logbook -> Array NoteEvent
materializeRegion from to lb =
  map (\e -> e { fireUnixMicros = e.fireUnixMicros - from })
    (filter (\e -> e.fireUnixMicros >= from && e.fireUnixMicros <= to)
      (lb.live <> concatMap _.events lb.chunks))

-- | Schedule the next loop iteration this far before its onset (perf ms).
replayLookaheadMs :: Number
replayLookaheadMs = 120.0

-- | True if this target was just toggled (< 120ms ago) — the second of a
-- | double-dispatched click. nowMicros advances via the Frame loop. Shared by
-- | the accordion panels and the GENERATE source LEDs.
tapBounced :: String -> State -> Boolean
tapBounced k s = k == s.lastTap && (s.nowMicros - s.lastTapMicros) < 120000.0

markTap :: String -> State -> State
markTap k s = s { lastTap = k, lastTapMicros = s.nowMicros }

-- | Lockstep (P4c): defer a synced gesture instead of applying it now. Tag it for
-- | `soundingStep + inputBufferSteps` — far enough ahead to clear the BEAM voice's
-- | scheduling lookahead — enqueue it locally (the Step loop applies it on that
-- | step, via `Reef.Input.applyInput`), and broadcast the SAME tick-tagged input to
-- | the rig, where reef_voice applies it on the same step. Both runtimes evolve
-- | identically through the edit — the flam-free property survives live editing.
-- | When the rig isn't attached the broadcast is skipped; the local queue still
-- | applies it, so the standalone webapp behaves the same (just quantized to the
-- | grid instead of instant).
-- | The model as it will be once the pending edits land: what a bulk edit
-- | and the bar's FREEZE read, so neither is a step behind a press.
effectiveSim :: State -> RI.SimState
effectiveSim st = RI.applyInputs (map _.input st.pending)
  { odo: st.odo, gen: st.gen, spread: st.genSpread, bias: st.genBias
  , seed: st.genSeed, frozen: st.genFrozen }

-- | A card button's cell edits. A roll is drawn here and sent as values.
shortcutInputs :: CellShortcut -> M.Odonus -> Effect (Array RI.Input)
shortcutInputs sc odo = case sc of
  VelAll v -> pure (every \i -> RI.SetCellVel i v)
  VelAccent -> pure (every \i -> RI.SetCellVel i (if i `mod` 4 == 0 then 115 else 90))
  VelRoll -> let l = M.velLimitOf odo in rolled \i -> RI.SetCellVel i <$> randomInt l.lo l.hi
  DurAll n -> pure (every \i -> RI.SetCellDur i n)
  DurRoll -> rolled \i -> RI.SetCellDur i <$> pick [ 1, 1, 2, 2, 3, 4 ]
  RatchetAll n -> pure (every \i -> RI.SetCellRatchet i n)
  RatchetRoll -> rolled \i -> do
    r <- randomInt 1 5
    RI.SetCellRatchet i <$> (if r == 1 then randomInt 2 4 else pure 1)
  GateAll b -> flips _.gate RI.ToggleGate (\_ -> pure b)
  GateRoll -> flips _.gate RI.ToggleGate (\_ -> chance 3 4)
  SkipAll b -> flips _.skip RI.ToggleSkip (\_ -> pure b)
  SkipRoll -> flips _.skip RI.ToggleSkip (\_ -> chance 1 5)
  GlideAll b -> flips _.glide RI.ToggleGlide (\_ -> pure b)
  GlideRoll -> flips _.glide RI.ToggleGlide (\_ -> chance 1 5)
  where
  cells = range 0 (length odo.cells - 1)
  every f = map f cells
  rolled f = traverse f cells
  pick xs = fromMaybe 1 <<< (xs !! _) <$> randomInt 0 (length xs - 1)
  chance k n = (_ <= k) <$> randomInt 1 n
  -- a boolean has only a toggle on the wire: toggle where it differs
  flips get toggle want = catMaybes <$> traverse
    ( \i -> do
        w <- want i
        pure case odo.cells !! i of
          Just c | get c /= w -> Just (toggle i)
          _ -> Nothing
    )
    cells

enqueue :: forall o m. MonadAff m => RI.Input -> H.HalogenM State Action Slots o m Unit
enqueue input = do
  st <- H.get
  -- STOPPED: the Step loop is gated on `sounding /= Silent`, so a deferred edit
  -- would sit in `pending` forever and the surface would be inert until playback.
  -- With nothing sounding there's no flam to avoid, so apply the edit NOW. The
  -- resulting setup state is exactly what the Push handoff ships to the rig, so
  -- lockstep starts from what you built while stopped.
  if st.sounding == Silent
    then H.modify_ \s ->
      let sim = RI.applyInputs [ input ]
                  { odo: s.odo, gen: s.gen, spread: s.genSpread, bias: s.genBias
                  , seed: s.genSeed, frozen: s.genFrozen }
      in s { odo = sim.odo, gen = sim.gen, genSpread = sim.spread, genBias = sim.bias
           , genSeed = sim.seed, genFrozen = sim.frozen }
    else do
      let tagStep = soundingStep st + inputBufferSteps
      -- The local model always buffers the edit (SOLO plays it locally); only the
      -- send to the rig is gated on ATLANTIS (onRig = not audible), so SOLO is silent
      -- to the rig. In ATLANTIS the handoff created the voice and these stream to it.
      H.modify_ \s -> s { pending = s.pending <> [ { step: tagStep, input } ] }
      when (st.sounding == Rig) $ for_ st.binnacle \bin ->
        liftEffect $ Transport.send (Binnacle.socket bin)
          ("reef-input " <> encodeTagged { tick: tagStep, input })

-- | Apply a Twister edit for RESPONSIVE feel. Unlike `enqueue` — which, while
-- | playing, DEFERS the input to a near-future model step to stay flam-free with the
-- | rig — this applies it to local state IMMEDIATELY, exactly as the on-screen knob
-- | does mid-drag. That removes the step-grid lag ("slow polling") AND fixes the
-- | boolean grids: the next message reads the freshly-applied state, so a crossing
-- | toggles once instead of thrashing on stale reads. On ATLANTIS it still broadcasts
-- | the tagged input so the rig converges, landing the edit on-grid (rig stays
-- | flam-free; only the local view runs ahead, as it already does under a knob drag).
twisterApply :: forall o m. MonadAff m => RI.Input -> H.HalogenM State Action Slots o m Unit
twisterApply input = do
  st <- H.get
  H.modify_ \s ->
    let sim = RI.applyInputs [ input ]
                { odo: s.odo, gen: s.gen, spread: s.genSpread, bias: s.genBias
                , seed: s.genSeed, frozen: s.genFrozen }
    in s { odo = sim.odo, gen = sim.gen, genSpread = sim.spread, genBias = sim.bias
         , genSeed = sim.seed, genFrozen = sim.frozen }
  when (st.sounding == Rig) $ for_ st.binnacle \bin ->
    liftEffect $ Transport.send (Binnacle.socket bin)
      ("reef-input " <> encodeTagged { tick: soundingStep st + inputBufferSteps, input })

-- | Tell the BEAM voice the current model-step length in beats (lockstep P4c). A
-- | no-op when the rig isn't attached. Sent on Push and on every STEP LENGTH change
-- | so reef_voice's grid tracks the frontend's — otherwise the BEAM keeps stepping
-- | at 1/16 while the frontend steps coarser, and the two desync.
-- | A recalled patch (`RecallPatch`, from a mark's code in Limulus) carries
-- | the feel the page keeps beside the model, which reef's state does not
-- | hold: swing, humanise, step length. Take them, and tell the rig as the
-- | page's own controls would.
adoptFeel :: forall o m. MonadAff m => Array RI.Input -> H.HalogenM State Action Slots o m Unit
adoptFeel inputs = for_ inputs case _ of
  RI.RecallPatch t -> for_ (parsePatch t) \p -> do
    before <- H.get
    H.modify_ _ { swing = p.swing, velHumanize = p.velHumanize }
    st <- H.get
    when (p.swing /= before.swing) (sendSwing st)
  _ -> pure unit

-- | Tell the BEAM voice the current swing fraction (lockstep P4f render stage 2). A
-- | no-op when the rig isn't attached. Swing lags the odd model steps by
-- | `swing × stepMs` on the audible onset; the rig applies the SAME shift to the same
-- | absolute-step parity so the groove renders identically. Sent on Push (fresh voice
-- | defaults to 0) and on the swing knob's release. Not tick-tagged — swing is timing
-- | expression, not model state, so it never enters the deterministic SimState.
sendSwing :: forall o m. MonadAff m => State -> H.HalogenM State Action Slots o m Unit
sendSwing st =
  when (st.sounding == Rig) $ for_ st.binnacle \bin ->
    liftEffect $ Transport.send (Binnacle.socket bin)
      ("reef-swing " <> show st.swing)

-- | Map a settled knob (target + final value) to the `Reef.Input` that sets it,
-- | for the DragEnd broadcast (lockstep P4c). Every knob setter is an ABSOLUTE,
-- | idempotent set (`fanOffsets n` → offset = i·n, etc.), so replaying the final
-- | value on the BEAM lands exactly where the frontend's drag settled. `Nothing`
-- | for the two local-only knobs (swing / velocity-humanise): those are expression
-- | that never leaves this runtime, like the humanise draws in the Step loop.
targetToInput :: KnobTarget -> Int -> Maybe RI.Input
targetToInput t v = case t of
  CellNote i -> Just (RI.SetNote i v)
  CellDur i -> Just (RI.SetCellDur i v)
  CellRatchet i -> Just (RI.SetCellRatchet i v)
  CellVel i -> Just (RI.SetCellVel i v)
  HeadDir h -> Just (RI.SetHeadDir h v)
  HeadEntry h -> Just (RI.SetHeadEntry h v)
  LineWave w control -> Just (RI.SetLineWave (w * 8 + control) v)
  LinePull -> Just (RI.SetLinePull v)
  HeadSpeed h -> Just (RI.SetHeadSpeedIx h v)
  HeadTransp h -> Just (RI.SetHeadTransp h v)
  HeadOffset h -> Just (RI.SetHeadOffset h v)
  HeadLen h -> Just (RI.SetHeadLen h v)
  HeadDiv h -> Just (RI.SetHeadPulses h v)
  HeadEStep h -> Just (RI.SetHeadEuclidSteps h v)
  Spread -> Just (RI.SetSpread v)
  GateLen -> Just (RI.SetGatePct v)
  FanOff -> Just (RI.FanOffsets v)
  StaggerLen -> Just (RI.StaggerLengths v)
  HeadSpread -> Just (RI.SpreadOctaves v)
  VelFloor -> Just (RI.SetVelFloor v)
  VelCeiling -> Just (RI.SetVelCeiling v)
  GenRate kind -> Just (RI.SetRate kind v)
  GenAmt kind -> Just (RI.SetAmt kind v)
  SwingAmt -> Nothing
  VelHuman -> Nothing

-- | The model step currently SOUNDING, off the shared Link clock — the same
-- | quantity reef_voice derives (`trunc(BeatNow / step_beats)`), so a step tagged
-- | here means the same step on the BEAM. A model step is the scheduler's 16th
-- | note (`gridCfg.stepBeats`), and the BEAM voice is told the same on Push, so
-- | both number model steps alike.
soundingStep :: State -> Int
soundingStep s = floor (s.clockBeat / gridCfg.stepBeats)

-- | How far ahead a synced input is scheduled. Must exceed reef_voice's scheduling
-- | lookahead (LOOKAHEAD_MS = 200ms) in steps, so the broadcast reaches the rig
-- | before it has drained that step: at 120bpm a 1/16 is 125ms, so 2 steps (250ms)
-- | clears it with margin. Fast tempi (≳160bpm) would want a larger buffer.
inputBufferSteps :: Int
inputBufferSteps = 2

-- | The rig WebSocket (purerl-tidal). Binnacle subscribes to the Link
-- | anchor here and relays gates/CV to es9-daemon.

-- | Ask for Web MIDI and open every output (an IAC bus into Ableton, a
-- | visitor's own synth), and the Twister's input. On the rig only: the web
-- | plays the Geode synths alone.
openMidi :: forall m. MonadAff m => H.HalogenM State Action Slots Output m Unit
openMidi = do
  -- a session already open (the web's MIDI toggle, pressed again) is let go
  -- first, or each Twister turn would arrive once per opening
  closeMidi
  -- Web MIDI out (async permission prompt) — e.g. an IAC bus into Ableton.
  { emitter: midiE, listener: midiL } <- liftEffect HS.create
  sub <- H.subscribe midiE
  H.modify_ _ { midiSession = { sub: Just sub, unlisten: pure unit } }
  liftEffect $ Midi.requestAccess \maccess -> case maccess of
    Just access -> do
      -- EVERY output port, because the routing table may name any of them —
      -- so adding a destination in the router works with no MIDI re-init.
      outs <- RO.openAll access
      -- Control surface IN (MidiFighter Twister, bank 1): route every incoming
      -- message through the SAME Action pipeline the trackpad uses, so a
      -- knob-turn is byte-identical to a knob-drag (and stays in lockstep on-rig).
      -- Missing surface → skip; the subscription lives for the session.
      minput <- Midi.findInput access twisterInputName
      HS.notify midiL (MidiReady outs)
      -- Through Helm's press-nudge guard first: a push always nudges the
      -- encoder, and a field-select push must not also edit a cell.
      feed <- Guard.guarded Guard.timing (HS.notify midiL <<< TwisterMsg)
      for_ minput \inp -> do
        unlisten <- Midi.onMessage inp \m ->
          for_ (HelmTwister.parse [ m.status, m.data1, m.data2 ]) feed
        HS.notify midiL (TwisterListening unlisten)
      mtwOut <- Midi.findOutput access twisterInputName
      for_ mtwOut (HS.notify midiL <<< TwisterOut)
    Nothing -> HS.notify midiL (MidiReady [])

-- | Let go of the open MIDI session, if any: the Twister's listener and the
-- | subscription its messages arrive on.
closeMidi :: forall m. MonadAff m => H.HalogenM State Action Slots Output m Unit
closeMidi = do
  st <- H.get
  liftEffect st.midiSession.unlisten
  for_ st.midiSession.sub H.unsubscribe
  H.modify_ _ { midiSession = { sub: Nothing, unlisten: pure unit }, twisterOut = Nothing }

rigUrl :: String
rigUrl = "ws://127.0.0.1:3012/ws"

-- | One Odonus step = a 16th note; poll at 25ms. Lookahead 180ms sits in the gap
-- | ABOVE the render-pipeline latency (~130-150ms, so absolute-scheduled notes are
-- | committed before their onset and fire on time) and BELOW the deferred-input
-- | buffer (inputBufferSteps × step ≈ 250ms @120bpm — a live edit must still be
-- | queued before the Step loop reaches its tagged step, so lookahead < that).
gridCfg :: Scheduler.GridConfig
gridCfg = { stepBeats: 0.25, lookaheadMs: 180.0, tickMs: 25 }

-- | One fired note on the head's Geode legs (`Routing.Out.playGeodeAt`), with
-- | this reading of ties and ratchets: a tie holds (nothing
-- | new; a firmware is struck, so there is nothing to slide), and a ratchet is
-- | its hits.
geodeNote :: RM.Table -> Number -> Number -> Int -> Maybe Int -> M.Fired -> Effect Unit
geodeNote routing atMs gateMs vel prev f = case prev, f.glide of
  Just q, true | q == f.pitch -> pure unit
  _, _ -> do
    let rat = if f.ratchet < 1 then 1 else f.ratchet
        sub = gateMs / toNumber rat
    for_ (range 0 (rat - 1)) \k ->
      void $ RO.playGeodeAt routing (RM.SOdonusHead f.headIdx)
        { note: f.pitch, velocity: vel, atMs: atMs + toNumber k * sub
        , durMs: if rat <= 1 then gateMs else sub * 0.85 }

-- | The MidiFighter Twister presents a MIDI port whose name contains this.
twisterInputName :: String
twisterInputName = "Twister"

-- | PUSH switch → active grid. Row 1 (enc 0..3) = the four cell VALUE grids; row 2
-- | (enc 4..7) = the three cell BOOLEAN grids + the MACRO pane. Other pushes are
-- | free (future banks). The "dedicated selector pushes" scheme.
twisterFieldForPush :: Int -> Maybe TwisterField
twisterFieldForPush = case _ of
  0 -> Just FNote
  1 -> Just FLen
  2 -> Just FRatchet
  3 -> Just FVel
  4 -> Just FGate
  5 -> Just FSkip
  6 -> Just FGlide
  7 -> Just FMacro
  _ -> Nothing

-- | A value-grid rotary: 0..127 → [lo,hi] → the same Set* input the knob emits.
valueRotary
  :: forall o m. MonadAff m
  => KnobTarget -> Int -> Int -> Int -> H.HalogenM State Action Slots o m Unit
valueRotary tgt lo hi d2 = for_ (targetToInput tgt (twisterScale lo hi d2)) twisterApply

-- | The MACRO grid: the 16 rotaries drive the Notes-pane globals (not the cells).
-- | Layout, row-major over the 4×4:
-- |   0 octave   1 degree    2 marbles-X  3 marbles-Y
-- |   4 gen-on   5 depth     6 rate       7 roll
-- |   8 step-div 9 gate%    10 swing     11 humanise
-- | Continuous knobs map absolute; gen-on crosses at the midpoint; roll is a
-- | one-shot per turn (debounced). Positions 12..15 are unused for now.
twisterMacro
  :: forall o m. MonadAff m
  => Int -> Int -> State -> H.HalogenM State Action Slots o m Unit
twisterMacro cell d2 st = case cell of
  0 -> twisterApply (RI.SetOctaveShift (twisterScale (-2) 2 d2))
  1 -> twisterApply (RI.SetDegShift (twisterScale 0 6 d2))
  2 -> H.modify_ _ { genBias = toNumber d2 / 127.0 }
  3 -> H.modify_ _ { genSpread = toNumber d2 / 127.0 }
  -- Generation on/off for the NOTES source specifically (not global freeze): fire
  -- the toggle only when the source disagrees with the knob (right ≥64 = on).
  4 -> for_ (find (\g -> g.kind == GNotes) st.gen) \g ->
         when (g.on /= (d2 >= 64)) (twisterApply (RI.ToggleGen GNotes))
  5 -> twisterApply (RI.SetAmt GNotes (twisterScale 0 100 d2))
  6 -> twisterApply (RI.SetRate GNotes (twisterScale 0 rateMax d2))
  7 -> unless (tapBounced "tw-roll" st) do
         H.modify_ (markTap "tw-roll")
         twisterApply RI.RollAllNotes
  8 -> do
         enqueue (RI.SetOdoClock (twisterScale 0 (length M.speedTable - 1) d2))
  9 -> enqueue (RI.SetGatePct (twisterScale 10 200 d2))
  10 -> do
         H.modify_ _ { swing = toNumber (twisterScale 0 60 d2) / 100.0 }
         H.get >>= sendSwing
  11 -> H.modify_ _ { velHumanize = twisterScale 0 40 d2 }
  _ -> pure unit

-- | Bank 2 rotary: each ROW is a voice (head 0..3); the four columns are
-- | pattern / euclid-k / euclid-n / transpose. `idx` is the 0..15 grid position.
twisterVoice :: forall o m. MonadAff m => Int -> Int -> H.HalogenM State Action Slots o m Unit
twisterVoice idx d2 =
  let voice = idx `div` 4
      knob = idx `mod` 4
  in case knob of
    0 -> twisterPattern voice d2
    1 -> valueRotary (HeadDiv voice) 0 16 d2          -- Euclidean k (pulses)
    2 -> valueRotary (HeadEStep voice) 1 16 d2         -- Euclidean n (steps)
    3 -> valueRotary (HeadTransp voice) (-24) 24 d2    -- per-voice transpose
    _ -> pure unit

-- | The pattern knob: access patterns are cycle-only in the model (no absolute
-- | setter), so map the absolute encoder to a target index and CYCLE the wrapping
-- | ring up to it — the same `CyclePattern` input the on-screen button uses,
-- | applied the needed number of times (Euclidean mod, so it wraps cleanly).
twisterPattern :: forall o m. MonadAff m => Int -> Int -> H.HalogenM State Action Slots o m Unit
twisterPattern voice d2 = do
  st <- H.get
  let nPat = length M.patternLibrary
  for_ (st.odo.heads !! voice) \h -> do
    let desired = twisterScale 0 (nPat - 1) d2
        delta = ((desired - h.patternIx) `mod` nPat + nPat) `mod` nPat
    for_ (replicate delta unit) \_ -> twisterApply (RI.CyclePattern voice)

-- | Drop monitor notes once they've scrolled off the left edge (~8s).
windowMicros :: Number
windowMicros = 8000000.0

-- | Bring the Twister's rings up to date with the model. Runs every frame and
-- | writes only what changed; see `Triggerfish.Odonus.Twister` for why a ring
-- | under a moving hand is left where the hand put it.
paintTwister :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
paintTwister = do
  st <- H.get
  for_ st.twisterOut \out -> do
    let writes = Tw.paint st { heard: st.twisterHeard, lit: st.twisterLit }
    unless (null writes) do
      liftEffect $ for_ writes \w -> WebMIDI.send out (HelmTwister.ring w.knob w.pos)
      H.modify_ \s -> s { twisterLit = foldl (\m w -> Map.insert w.cc w.pos m) s.twisterLit writes }

-- | ~30fps UI ticker that scrolls the scope + refreshes the clock readout.
-- | Driven by `setInterval` (a browser timer) rather than a forked Aff
-- | `forever` loop — the latter can silently fail to run for the component's
-- | life (the symptom: audio tracked Link via the scheduler's own
-- | setInterval while this loop was dead, freezing the whole UI). This is the
-- | same robust mechanism Scheduler.startGrid uses.
frameTimer :: forall m. MonadAff m => m (HS.Emitter Action)
frameTimer = liftEffect do
  { emitter, listener } <- HS.create
  _ <- setInterval 33 (HS.notify listener Frame)
  pure emitter

-- | `sideways`: the pointer's x, negated, stands for its y, so a drag to the
-- | right raises the value as a drag upward does (140px the whole range).
setupDrag :: forall o m. MonadAff m => Boolean -> H.HalogenM State Action Slots o m H.SubscriptionId
setupDrag sideways =
  H.subscribe $ HS.makeEmitter \emit -> do
    moveFn <- eventListener \e -> case ME.fromEvent e of
      Just me -> emit (DragMove (if sideways then negate (ME.clientX me) else ME.clientY me))
      Nothing -> pure unit
    upFn <- eventListener \_ -> emit DragEnd
    target <- Window.toEventTarget <$> window
    addEventListener (EventType "mousemove") moveFn false target
    addEventListener (EventType "mouseup") upFn false target
    pure do
      removeEventListener (EventType "mousemove") moveFn false target
      removeEventListener (EventType "mouseup") upFn false target

-- | Like `setupDrag`, but for a REPLAY region drag: emits `RegionMove` with BOTH
-- | pointer coords (padNorm needs clientX + clientY) and `RegionUp` on release.
setupRegionDrag :: forall o m. MonadAff m => H.HalogenM State Action Slots o m H.SubscriptionId
setupRegionDrag =
  H.subscribe $ HS.makeEmitter \emit -> do
    moveFn <- eventListener \e -> case ME.fromEvent e of
      Just me -> emit (RegionMove (ME.clientX me) (ME.clientY me))
      Nothing -> pure unit
    upFn <- eventListener \_ -> emit RegionUp
    target <- Window.toEventTarget <$> window
    addEventListener (EventType "mousemove") moveFn false target
    addEventListener (EventType "mouseup") upFn false target
    pure do
      removeEventListener (EventType "mousemove") moveFn false target
      removeEventListener (EventType "mouseup") upFn false target

-- ---------------------------------------------------------------------------
-- render
-- ---------------------------------------------------------------------------

-- | Fullscreen, no margins: a right→left signal chain of full-height panels,
-- | mirroring the scope's leftward note-flow. GRID ← PLAYHEADS ← QUANTIZE ←
-- | SCOPE. The grid authors integers, the playheads shift them in degree-space,
-- | the quantizer collapses degrees to pitches, the scope shows them flowing out
-- | the left. (The eDSL SOURCE pane was retired — the patch's source now lives
-- | only on the shell's Tidal page; `AskSource`/`patchText` still answer it.)
render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render s =
  HH.div
    -- The whole surface is non-selectable: knob drags and toggle/matrix clicks
    -- never start a text selection. Content fills it at full height; the stage
    -- switch is in the nav (`stageTabs`), not floating over the surface.
    [ style $ "position:fixed;top:var(--tf-bar);left:var(--tf-left,0px);right:var(--tf-right,0px);bottom:0;overflow:hidden;"
        <> "user-select:none;-webkit-user-select:none;"
        <> surfaces s.material
        <> "background:var(--od-ground);font-family:Georgia,serif" ]
    [ riverControls s
    , case s.stage of
        -- KEY carries the SCENES song machinery in one merged column (#139); it now
        -- sits at the RHS so the working order reads Scope · Playheads · Odonus ·
        -- Generate · Key (the source/song settings live to the right of the grid).
        Perform ->
          HH.div
            [ style "height:100%;display:flex;align-items:stretch;overflow-x:auto;overflow-y:hidden" ]
            ( [ scopePanel s, playheadsPanel s ] <> case s.material of
                Grid -> [ gridPanel s, generatePanel s, cellParamsPanel s ]
                Line -> [ linePanel s ] )
        Review -> replayPanel s
    , if s.voicesOpen then voicesModal (effectiveSim s).odo else HH.text ""
    , if s.soundOpen then Sound.soundModal (Sound.headSounds s.soundCurious s.routing s.soundLib.synths s.soundLib.presets) else HH.text ""
    ]

-- | **The page's surfaces, by machine** (AC, 2026-11-16): the views paint
-- | their panels, rules and strips with these variables, so Melichthys is
-- | told apart from Odonus by its paper alone, whiter where Odonus is beige.
-- | The inks and the accents are the same on both.
surfaces :: Material -> String
surfaces = case _ of
  Grid ->
    "--od-ground:#b7b1a0;--od-paper:#efece1;--od-paper-dim:#e9e5d8;--od-paper-shade:#e6e2d4;"
      <> "--od-highlight:#e6dfc8;--od-rule:#ddd9cb;--od-rule-deep:#cfcabb;--od-strip:#cbc6b6;--od-strip-deep:#c4bfb0;"
  Line ->
    "--od-ground:#cdcecf;--od-paper:#fdfdfb;--od-paper-dim:#f3f3f1;--od-paper-shade:#efefec;"
      <> "--od-highlight:#efe9d6;--od-rule:#e4e4e1;--od-rule-deep:#d8d8d5;--od-strip:#d4d4d1;--od-strip-deep:#cacac7;"

-- | Each voice's calibration for a poly instrument, by the labels DeepStar
-- | files them under, from the `vco-calibrations` fetch (none: nominal).
polyTables :: Array Amphora.LibItem -> RM.InstrumentId -> Array (Array Table)
polyTables items inst = map (maybe [] pure) (Poly.tablesFor (polyLabels inst) items)

polyLabels :: RM.InstrumentId -> Array String
polyLabels = case _ of
  RM.Saich -> [ "saich-1", "saich-2", "saich-3", "saich-4" ]
  -- one table: Rings presents one pitch input however many voices it holds
  RM.Rings -> [ "rings-1" ]

-- | The calibration of the oscillator on an ES-9 pitch jack, if one is known.
lineTable :: Array Amphora.LibItem -> Int -> Array Table
lineTable items jack = case RM.es9JackVco jack of
  Just label -> maybe [] pure (join (head (Poly.tablesFor [ label ] items)))
  Nothing -> []

-- | Tell the rig where the heads go (`odonus-routing`), when it is the rig
-- | that sounds: the routing table's legs for heads I-IV, resolved against
-- | the ports that exist (`Routing.Out.voiceRouting`). Not before MIDI access
-- | arrives: with no ports known every leg resolves to nothing, and pushing
-- | that would silence the rig.
-- | The synths and presets as stored, for the SOUND modal.
readSoundLib :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
readSoundLib = do
  synths <- liftEffect Instruments.load
  presets <- liftEffect Presets.load
  H.modify_ _ { soundLib = { synths, presets } }

pushRouting :: forall o m. MonadAff m => H.HalogenM State Action Slots o m Unit
pushRouting = do
  st <- H.get
  let
    -- the calibrations, as the fetch found them: an ES-9 line's oscillator by
    -- its pitch jack, and each voice of a poly instrument
    cal = { line: lineTable st.vcoTables, poly: polyTables st.vcoTables }
  when (st.sounding == Rig && not (null st.outs)) $ for_ st.binnacle \bin ->
    liftEffect $ Transport.send (Binnacle.socket bin)
      ("odonus-routing " <> RR.encodeVoiceRouting (RO.voiceRouting st.outs st.routing cal (map RM.SOdonusHead [ 0, 1, 2, 3 ])))
