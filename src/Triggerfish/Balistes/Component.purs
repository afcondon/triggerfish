-- | Triggerfish.Balistes — a multilane drum machine, dressed in the
-- | Hainbach/Braun panel: rhythms written step by step on the 16 lanes of one
-- | kit (`Reef.Balistes.Pattern`), banked by name, and played here or on the
-- | rig through the shared `Reef.Balistes.Fixed` render. Output goes where the
-- | routing table sends each lane, clocked by Binnacle (free-run → Link-lock),
-- | exactly like Odonus.
module Triggerfish.Balistes.Component (component, Output(..)) where

import Prelude

import Triggerfish.Web as Web

import Data.Array (concatMap, deleteAt, filter, find, findIndex, head, insertAt, last, length, mapWithIndex, modifyAt, null, partition, range, (!!))
import Data.Ord (abs)
import Reef.Balistes.Kit as Kit
import Data.Tuple (Tuple(..), fst, snd)
import Data.Foldable (all, any, elem, foldl, for_, minimum)
import Data.Map as Map
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Triggerfish.Balistes.Follow as Follow
import Triggerfish.StageCopy as StageCopy
import Data.String (contains) as String
import Data.String.Common (trim) as String
import Data.String.Pattern (Pattern(..)) as String
import Effect (Effect)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Effect.Timer (setInterval)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Subscription as HS
import Binnacle as Binnacle
import Binnacle.Clock as Clock
import Binnacle.Midi as Midi
import Binnacle.Scheduler as Scheduler
import Binnacle.Transport as Transport
import Reef.Balistes.Protocol (encodeFixed)
import Reef.Balistes.Fixed as RF
import Reef.Balistes.Pattern as P
import Triggerfish.Routing.Model as RM
import Triggerfish.Geode as Geode
import Binnacle.Time (perfNow)
import Triggerfish.Routing.Out as RO
import Triggerfish.Routing.Store as RStore
import Reef.Routing as RR
import Triggerfish.Balistes.Types
  ( ClickMode(..)
  , DragKind(..), Paint(..), Spot, State, Action(..), activePattern, selectedPattern, patternAt, rhythmEntries, rigUrl, gridCfg
  , editVel, fillShown )
import Triggerfish.Browser as Browser
import Triggerfish.Balistes.TriSnapshot (TriSnapshot(..), parseTri, printTri, retiredGrids, rhythmContent, rhythmOfContent)
import Triggerfish.Glyph as G
import Triggerfish.GlyphView (faIcons)
import Triggerfish.Library as Library
import Triggerfish.Preset (Preset, indexOfContent, newPreset, presetAlias, presetDoc, presetGlyph, rename, withWords, wordsOf)
import Triggerfish.Balistes.Widgets (armBtn)
import Triggerfish.Balistes.View.Fixed (cellStrip, fixedSvg, lengthControl)
import Triggerfish.Macro (Form(..), parseLane)
import Triggerfish.Balistes.Store as Store
import Triggerfish.Balistes.Remote as Remote
import Triggerfish.Balistes.Lepidoptera (printPattern, parsePattern)
import Triggerfish.Balistes.Stage as Stage
import Triggerfish.SourceQuery (Query(..))
import Triggerfish.Transport (Mode(..), Sounding(..))
import Triggerfish.Transport.Store as TStore
import Triggerfish.Ui.Style (engrave, style)
import Web.Event.Event (EventType(..))
import Web.Event.Event as E
import Web.Event.EventTarget (addEventListener, eventListener, removeEventListener)
import Web.HTML (window)
import Web.HTML.Window as Window
import Web.UIEvent.MouseEvent as ME
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.KeyboardEvent.EventTypes as KET
import Web.HTML.HTMLInputElement as HInput
import Web.HTML.HTMLTextAreaElement as HTextArea
import Halogen.Query.Event as HQE

-- | The upward message to the shell: Balistes' identity-chip view (or `Nothing`
-- | when nothing is parked), for the six-machine status board. Raised from the
-- | Frame loop only when the view changes (see `chipViewOf`).
data Output
  = IdentityChanged (Maybe G.ChipView)
  -- The arrangement lane was edited here. The shell owns and persists it, so we
  -- report rather than store: it lands in `macroLanes` and is mirrored straight
  -- back down, which is also what keeps the rack-wide TIDAL page in step.
  | LaneEdited String

component :: forall i m. MonadAff m => H.Component Query i Output m
component =
  H.mkComponent
    { initialState: \_ ->
        { sounding: Silent, playStep: 0
        , binnacle: Nothing, outs: [], routing: RM.defaultTable, midiName: "…"
        , clockTempo: 120.0, clockLocked: false, clockBeat: 0.0, clockBar: 0, anchorCount: 0
        , nowMicros: 0.0, dragging: Nothing, paint: Nothing, dragSub: Nothing
        , presets: []
        , identity: Nothing, lastChip: Nothing
        , active: 0, unfolded: false, clickMode: Assemble, laneEditOpen: false, fixedSel: 0, lane: "", laneReadout: "", selected: [], cursor: Nothing, copied: [], mutes: 0, fill: false, fillHeld: false, rigFill: Nothing, rigFillQueue: [], pressFill: Nothing
        , scratchFixed: Nothing
        , stageRhythms: Nothing, shelf: Nothing, undoDelete: Nothing, follow: Nothing, followQueue: [] }
    , render
    , eval: H.mkEval H.defaultEval
        { handleAction = handleAction, handleQuery = handleQuery, initialize = Just Initialize }
    }

-- | Answer the shell: the drawer, the bar, the source (the rhythm that plays,
-- | printed), the lane, the clock and the transport.
handleQuery :: forall m a. MonadAff m => Query a -> H.HalogenM State Action () Output m (Maybe a)
handleQuery = case _ of
  -- The browser drawer (docs/kb/plans/the-deck.md, 2026-10-05): each beat by
  -- its name; a Grids beat kept from before Grids was removed is tagged so.
  AskBrowser reply -> do
    s <- H.get
    let row i p = { slot: i, name: fromMaybe "untitled" p.name, icons: (presetGlyph p).icons, tag: if retiredGrids p.content then "Grids (retired)" else maybe "" machineTag (parseTri p.content), current: s.identity == Just p.content, section: "", builtin: false, drag: Stage.rhythmDrag p, hint: Stage.rhythmHint p, actions: [ "delete" ] }
    pure (Just (reply { title: "Beats", modes: false, keep: "keep (c)", keepTip: "keep adds the beat playing now, as a new row", notice: maybe "" (\d -> "Deleted " <> fromMaybe "untitled" d.preset.name) s.undoDelete, rows: mapWithIndex row s.presets }))
  BrowserRecall i _ next -> do
    H.modify_ _ { undoDelete = Nothing }
    recallPreset i
    pure (Just next)
  BrowserKeep next -> do
    H.modify_ _ { undoDelete = Nothing }
    captureNow
    pure (Just next)
  -- the drawer's delete (it asks first), and its undo
  BrowserAction i "delete" next -> do
    s <- H.get
    for_ (s.presets !! i) \preset -> do
      H.modify_ (deletePresetAt i >>> _ { undoDelete = Just { at: i, preset } })
      persist
    pure (Just next)
  BrowserAction _ _ next -> pure (Just next)
  BrowserUndo next -> do
    s <- H.get
    for_ s.undoDelete \d -> do
      H.modify_ _ { presets = fromMaybe (s.presets <> [ d.preset ]) (insertAt d.at d.preset s.presets), undoDelete = Nothing }
      persist
    pure (Just next)
  AskBar reply -> pure $ Just $ reply
    { tabs: [], marks: "", icons: [], rebusTip: "", pickers: []
    , help: "RYTM: click toggles a hit; drag along a row paints or erases; drag a hit up or down for its velocity. "
        <> "Shift-click or shift-drag selects; then ⌫ clears, ← → move, ⌘C ⌘V copy and paste at the last cell pressed, Esc deselects. "
        <> "FILL (or hold F) plays and edits the fill; with it on, a lane's M mutes the lane in the fill. "
        <> "M on a lane head mutes it. Click a lane's name to hear it."
    , chips: []
    , helpPulse: false
    , layers: []
    }
  BarAction _ next -> pure (Just next)
  BrowserDrop _ next -> pure (Just next)
  BrowserRename i name next -> do
    H.modify_ \s -> s { presets = rename i (String.trim name) s.presets, undoDelete = Nothing }
    persist
    pure (Just next)
  -- No marks here: asked for its text, the shell falls back to AskSource.
  AskMarkText _ -> pure Nothing
  AddMarkSnapshot _ _ _ next -> pure (Just next)
  SetRouting t k -> do
    H.modify_ _ { routing = t }
    pushRouting
    pure (Just k)
  -- this machine as text: the rhythm that plays, printed
  AskSource reply -> do
    s <- H.get
    pure (Just (reply (maybe "" printPattern (activePattern s))))
  PutSource _ next -> pure (Just next)   -- shell never rewrites Balistes's kit
  -- The lane mirror. Guarded on inequality so the round-trip of our OWN edit is a
  -- no-op: without it, every push would rewrite the field the user is typing in
  -- and the caret would jump to the end on each tick.
  PutLane t r next -> do
    H.modify_ \s -> s { lane = if t == s.lane then s.lane else t, laneReadout = r }
    pure (Just next)
  -- No stage axis yet, so URL routing to this machine stops at the machine
  -- segment (`#balistes`). When it grows one, parse the segments here.
  SetStagePath _ next -> pure (Just next)
  AskClock reply -> do
    s <- H.get
    pure (Just (reply { tempo: s.clockTempo, locked: s.clockLocked }))
  SyncFree startMicros tempo next -> do
    s <- H.get
    for_ s.binnacle \bin ->
      liftEffect (Clock.setFreeBaseline (Binnacle.clock bin) { startMicros, tempo })
    pure (Just next)
  -- The ONE transport query (control-surface MISU refactor). The shell pushes this
  -- machine's derived `Sounding`; drum hits are one-shots so there's nothing to
  -- note-off — we only act on the rig edges: entering Rig hands off (re-issuing Rig
  -- re-hands-off), leaving Rig stops the voice. Local emission gates on `== Local`.
  SetSounding s next -> do
    st <- H.get
    -- Stopping, or leaving the rig, stops the rig's voice: the page's beat,
    -- or the line it is following.
    when ((st.sounding == Rig || isJust st.follow) && s /= Rig) $
      for_ st.binnacle \bin -> toRigVoice bin "balistes-stop"
    -- Geode legs play in either mode, so any stop ends their notes
    when (st.sounding /= Silent && s == Silent) (liftEffect Geode.silence)
    H.modify_ _ { sounding = s }
    -- Playing on the rig pushes the page's beat, unless a line is playing it
    -- (resuming a line is the shell's: Triggerfish.Standalone's Play).
    when (s == Rig && isNothing st.follow) (handleAction PushBalistes)
    pure (Just next)
  AskSounding reply -> do
    s <- H.get
    pure (Just (reply s.sounding))
  -- A5 library manager: the fixed-rhythm library, each as its balistesPattern eDSL.
  AskLibrary reply -> do
    s <- H.get
    pure (Just (reply (map (\(Tuple _ p) -> { name: p.name, text: printPattern p }) (rhythmEntries s))))
  LoadEntry i next -> do
    H.modify_ _ { active = i }
    pure (Just next)
  -- parsePattern is strict (only `balistesPattern` text), so it self-guards.
  ImportText txt reply -> case parsePattern txt of
    Just p -> do
      H.modify_ \s -> s { presets = s.presets <> [ presetOfRhythm p ], active = length s.presets }
      persistLib
      pure (Just (reply true))
    Nothing -> pure (Just (reply false))
  -- No pitch quantiser — the rig's harmonic context doesn't apply to Balistes.
  -- The shell's CAPTURE hotkey: bank the current playing-state and park identity
  -- on it (the chip shows the freshly-minted glyph, held). See captureNow.
  Capture next -> do
    captureNow
    pure (Just next)
  -- The status-board chip's recall menu: report each preset as its glyph alias (the
  -- shell reconstructs the coloured glyph via glyphFromAlias, faithful because
  -- colour follows the icon name), and recall a chosen preset.
  AskBank reply -> do
    s <- H.get
    pure (Just (reply (mapWithIndex (\i p -> { slot: i, alias: presetAlias p, name: fromMaybe "" p.name, starred: p.starred }) s.presets)))
  RecallSlot i next -> do
    recallPreset i
    pure (Just next)
  StarSlot i next -> do
    H.modify_ \s -> s { presets = fromMaybe s.presets (modifyAt i (\p -> p { starred = not p.starred }) s.presets) }
    persist
    pure (Just next)
  DeleteSlot i next -> do
    H.modify_ (deletePresetAt i)
    persist
    pure (Just next)

-- | Bank the current playing-state as a preset — the CAPTURE hotkey / button. DEDUPS
-- | by content (identical state ⇒ identical glyph): if it's already banked, just
-- | re-park `identity` on it; otherwise append an anonymous preset. Either way the
-- | chip shows the glyph held, and we persist. No-op only if no rhythm is in view.
captureNow :: forall m. MonadAff m => H.HalogenM State Action () Output m Unit
captureNow = do
  s <- H.get
  case printTri <$> captureTri s of
    Nothing -> pure unit
    Just text -> do
      case indexOfContent text s.presets of
        Just _ -> H.modify_ _ { identity = Just text }
        Nothing -> do
          -- named for the machine it runs on and the time, until renamed
          at <- liftEffect Browser.stamp
          let named = maybe "Beat" machineTag (parseTri text) <> " · " <> at
          H.modify_ \st -> st
            { presets = st.presets <> [ newPreset text (Just named) ]
            , identity = Just text
            }
      persist

-- | The machine a beat runs on, as the browser tags it.
machineTag :: TriSnapshot -> String
machineTag (TSFixed _) = "Rytm"

-- ---------------------------------------------------------------------------
-- handleAction
-- ---------------------------------------------------------------------------

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Initialize -> do
    -- Same rig handshake as Odonus: Binnacle free-runs at 120 until the Link
    -- anchor arrives, then phase-locks, so Balistes plays solo or in ensemble.
    bin <- liftEffect $ Binnacle.connect { url: Web.rigUrl rigUrl, tempo: 120.0 }
    { emitter: stepE, listener: stepL } <- liftEffect HS.create
    _ <- H.subscribe stepE
    _ <- liftEffect $ Scheduler.startGrid (Binnacle.clock bin) gridCfg \tick ->
      HS.notify stepL (Step tick)
    frameE <- frameTimer
    _ <- H.subscribe frameE
    win <- liftEffect window
    _ <- H.subscribe $ HQE.eventListener KET.keydown (Window.toEventTarget win) (Just <<< RytmKey)
    _ <- H.subscribe $ HQE.eventListener KET.keyup (Window.toEventTarget win) (Just <<< RytmKeyUp)
    { emitter: midiE, listener: midiL } <- liftEffect HS.create
    _ <- H.subscribe midiE
    -- the web build plays only its own synth: it never asks for MIDI
    unless Web.onTheWeb $ liftEffect $ Midi.requestAccess \maccess -> case maccess of
      Just access -> do
        outs <- RO.openAll access
        names <- Midi.outputNames access
        -- The status line no longer names ONE port, because routing no longer
        -- has one: which ports matter is now a property of the table, so the
        -- "is anything missing" judgement is made in the view against
        -- `st.routing` (see `routingHealth`). Here we only record what exists.
        let nm = show (length names) <> " ports"
        HS.notify midiL (MidiReady outs nm)
      Nothing -> HS.notify midiL (MidiReady [] "unavailable")
    -- restore the saved artefact: the rhythm library AND the ARRANGE rail (bank +
    -- Falls back to the bundled patterns / empty bank.
    -- The bank is what Amphora keeps (`Triggerfish.Library`): this browser's
    -- copy at once, Amphora's when it answers or changes elsewhere. The first
    -- time, it starts from what this browser kept before and the old
    -- `balistes-grid` rhythms.
    legacy <- liftEffect (maybe [] _.presets <$> Store.load)
    { emitter: libE, listener: libL } <- liftEffect HS.create
    _ <- H.subscribe (LibraryChanged <$ libE)
    opened <- liftEffect $ Library.open (presetDoc "balistes" (map presetOfRhythm <$> Remote.fetchLibrary)) legacy (HS.notify libL unit)
    H.modify_ _ { presets = withWords opened.items, shelf = Just opened.shelf }
    H.modify_ _ { binnacle = Just bin }
    -- The rig's stage keeps a copy of the named rhythms, which a
    -- `balistes $ "<a b>"` line plays by name: subscribe on every connect,
    -- since a rig restart empties it.
    { emitter: stageE, listener: stageL } <- liftEffect HS.create
    _ <- H.subscribe stageE
    liftEffect $ Binnacle.onAppMessage bin (HS.notify stageL <<< StageFrameIn)
    liftEffect $ Binnacle.onOpen bin (HS.notify stageL StageOpen)

  Step tick -> do
    -- what the rig's line plays from this step on, shown before the step runs
    H.modify_ \s -> case partition (\f -> f.step <= tick.index) s.followQueue of
      { yes: [], no: _ } -> s
      { yes, no } -> foldl (flip showNow) (s { followQueue = no }) yes
    -- and what its fill line makes of FILL, likewise; written only when it
    -- changes, as every state write redraws the page
    st0 <- H.get
    case partition (\f -> f.step <= tick.index) st0.rigFillQueue of
      { yes: [], no: _ } -> pure unit
      { yes, no } ->
        let on = maybe st0.rigFill _.on (last yes)
        in H.modify_ _ { rigFillQueue = no, rigFill = on }
    st <- H.get
    -- Atlantis keeps the schedulers RUNNING and mutes only the emit — see
    -- Triggerfish.Transport: "the frontend is muted but keeps its schedulers
    -- running (lockstep animation)". Gating the whole handler on Local froze
    -- the playhead in Atlantis.
    --
    -- Silent is different: nothing plays anywhere, so there is nothing to
    -- co-simulate, and a step here would only re-render the grid to move a
    -- playhead nobody is listening to. Balistes does no per-step work while
    -- stopped.
    -- Following a line the rig plays: the model runs to show it, but the rig
    -- is what sounds, and a rest shows nothing moving.
    let following = isJust st.follow
        audible = st.sounding == Local && not following
        offset = maybe 0 _.from st.follow
    unless ((st.sounding == Silent && not following) || maybe false _.rest st.follow) case activePattern st of
      -- Derive the step from the tick (no internal navigator), then emit each
      -- used lane's hit verbatim at its kit note + velocity. Reads
      -- `activePattern` so an ephemeral recalled snapshot (scratchFixed) plays too.
      Nothing -> pure unit
      Just pat -> do
        let stepMs = 0.25 * 60000.0 / max 30.0 st.clockTempo
        liftEffect $
          -- the SHARED fixed-rhythm render (Reef.Balistes.Fixed.renderFixed) — the
          -- exact code the BEAM voice runs, keyed off the same absolute step, so a
          -- pushed fixed rhythm plays in lockstep. The frontend projects its rich
          -- pattern onto the wire-flat reef pattern (toWire).
          for_ (filter (\e -> Kit.audible st.mutes e.note) (RF.renderFixedFill (fillShown st) (P.toWire pat) (tick.index - offset))) \e -> do
            let delay = max 0.0 (tick.delayMs + toNumber e.pushMs)
            when audible $ emitHit st.outs (RO.soloDrumRouting st.outs st.routing kitNotes) stepMs delay
              e.note e.durMs e.velocity e.ratchet
            unless following $ geodeHit st.routing stepMs delay e.note e.durMs e.velocity e.ratchet
        H.modify_ _ { playStep = (tick.index - offset) `mod` pat.steps }
  Frame -> do
    st <- H.get
    case st.binnacle of
      Just bin -> do
        now <- liftEffect $ Clock.unixMicrosNow (Binnacle.clock bin)
        r <- liftEffect $ Clock.read (Binnacle.clock bin)
        -- Write only when something drawn or read has moved. Every write
        -- re-renders the whole panel, and at 30 a second, stopped, that was most
        -- of this page's idle CPU. What is drawn: the bar (the tempo and the
        -- lock are the shell's, in its bar); what is read:
        -- the tempo (step length).
        let moved = r.tempo /= st.clockTempo || r.locked /= st.clockLocked
              || r.bar /= st.clockBar || r.anchorCount /= st.anchorCount
        -- the Geode effects that sync (Magnetite) follow the clock's tempo
        liftEffect (Geode.followTempo r.tempo)
        when moved $ H.modify_ \s -> s
          { nowMicros = now
          , clockTempo = r.tempo
          , clockLocked = r.locked
          , clockBeat = r.beat
          , clockBar = r.bar
          , anchorCount = r.anchorCount
          }
      Nothing -> pure unit
    -- Report the identity chip up to the shell's status board, but only when it
    -- actually changed (this fires ~30×/s) — capture/recall/divergence all land here.
    s2 <- H.get
    let cv = chipViewOf s2
    when (cv /= s2.lastChip) do
      H.modify_ _ { lastChip = cv }
      H.raise (IdentityChanged cv)

  StageOpen -> do
    H.modify_ _ { stageRhythms = Nothing }
    st <- H.get
    for_ st.binnacle \bin -> liftEffect (Transport.send (Binnacle.socket bin) StageCopy.subscribeLine)
  -- the stage's whole table, on subscribing: it gets any of our rhythms it
  -- lacks, and loses any we have deleted
  -- Another browser changed the bank (or this one's change was kept on top
  -- of theirs): show it, and the stage follows.
  LibraryChanged -> do
    st <- H.get
    for_ st.shelf \shelf -> do
      items <- liftEffect (Library.current shelf)
      H.modify_ _ { presets = withWords items, undoDelete = Nothing }
    publishRhythms
  StageFrameIn msg -> do
    -- The stage's beats are everyone's: only those this bank names count as
    -- ours, so connecting adds and updates ours and never deletes another
    -- browser's. A delete is only ever a beat this page had and lost.
    for_ (StageCopy.table Stage.stagePrefix msg) \held -> do
      H.modify_ \s -> s { stageRhythms = Just (StageCopy.ours held (Stage.bankRhythms s.presets)) }
      publishRhythms
    for_ (Follow.parseNow msg) \now ->
      H.modify_ \s -> s { followQueue = s.followQueue <> [ now ] }
    for_ (Follow.parseFillAt msg) \at ->
      H.modify_ \s -> s { rigFillQueue = s.rigFillQueue <> [ at ] }
    when (Follow.endsLine msg) $
      H.modify_ _ { follow = Nothing, followQueue = [] }
  MidiReady outs nm -> do
    H.modify_ _ { outs = outs, midiName = nm }
    -- a saved IAC bus this browser no longer has: moved to the one it has
    healed <- liftEffect (RStore.heal (RO.portNames outs))
    for_ healed \t -> H.modify_ _ { routing = t }
    pushRouting

  DragMove clientY -> do
    st <- H.get
    case st.dragging of
      Just d
        | d.startY == 0 -> H.modify_ _ { dragging = Just d { startY = clientY } }
        | otherwise -> do
            let dist = d.startY - clientY
            case d.kind of
              -- up or down on a hit shapes its velocity, a unit a pixel, and
              -- the whole selection's with it if the hit is in it; the strip
              -- shows it as it moves
              DHit lane step -> case st.paint of
                Just Undecided | abs dist >= 4 ->
                  let origin = { lane, step }
                      group = if elem origin st.selected then st.selected else [ origin ]
                      vels = map (\spot -> { spot, vel: maybe editVel (\p -> (P.cellAt p spot.lane spot.step).vel) (selectedPattern st) }) group
                  in H.modify_ _ { paint = Just (Shaping vels), selected = group }
                Just (Shaping vels) ->
                  H.modify_ \s -> foldl (\acc v -> modRhythmAt acc.fixedSel (P.modifyCell v.spot.lane v.spot.step _ { vel = clamp 1 127 (v.vel + dist) }) acc) s vels
                _ -> pure unit
      Nothing -> pure unit
  DragEnd -> do
    st <- H.get
    for_ st.dragSub H.unsubscribe
    H.modify_ _ { dragging = Nothing, dragSub = Nothing, paint = Nothing, pressFill = Nothing }
    case st.dragging, st.paint of
      -- a press and release on a hit, without moving, removes it
      Just { kind: DHit lane step }, Just Undecided -> do
        H.modify_ \s -> (modRhythmAt s.fixedSel (P.modifyCell lane step (P.removeIn (pressLayer st))) s)
          { selected = filter (_ /= { lane, step }) s.selected }
        persistLib
      Just { kind: DHit _ _ }, Just (Selecting _) -> pure unit
      Just { kind: DHit _ _ }, Just _ -> persistLib
      _, _ -> pure unit

  BankNow -> captureNow

  SetLane t -> do
    H.modify_ _ { lane = t }
    H.raise (LaneEdited t)
  -- Click-to-assemble: append a pattern's name to the lane. Names with spaces are
  -- quoted, which is what the macro-tidal grammar wants ("quoted names" — Amphora
  -- labels routinely contain spaces, and `lo house 110` is three atoms unquoted).
  InsertLaneToken name -> do
    st <- H.get
    let tok = if String.contains (String.Pattern " ") name then "\"" <> name <> "\"" else name
        joined = (if st.lane == "" then "" else st.lane <> " ") <> tok
    H.modify_ _ { lane = joined }
    H.raise (LaneEdited joined)

  RecallPreset i -> recallPreset i
  StarPreset i ->
    H.modify_ \s -> s { presets = fromMaybe s.presets (modifyAt i (\p -> p { starred = not p.starred }) s.presets) }
  DeletePreset i -> do
    H.modify_ (deletePresetAt i)
    persist
  -- switching pattern changes what the next Step plays; hits are one-shot, so
  -- nothing to silence. Once pushed, the rig swaps the rhythm in place too.
  SelectPattern i -> do
    -- a deliberate selection clears any ephemeral recalled snapshot, and fixes
    -- the SELECTION too, so what is shown and what sounds agree.
    H.modify_ _ { active = i, scratchFixed = Nothing, fixedSel = i }
    repushFixed
  ToggleUnfold -> H.modify_ \s -> s { unfolded = not s.unfolded }
  -- A press on a cell (AC, 2026-10-14): on an empty cell it adds a hit and
  -- paints along the row; on a hit, what it does waits for the pointer (see
  -- `Paint`). Shift-click adds a hit to the selection or takes it out, and
  -- shift-drag adds every hit in the rectangle; painting deselects. Every press moves the cursor,
  -- where a paste lands. On a recalled snapshot the first edit makes an
  -- editable copy (`thawed`) rather than doing nothing. The rhythm is saved
  -- and sent to the rig once, when the press ends.
  CellDown lane step shift -> do
    s0 <- H.get
    sid <- setupDrag
    let s = (thawed s0) { cursor = Just { lane, step }, pressFill = Just (fillShown s0) }
        origin = { lane, step }
        lit = litAt s origin
        press = { kind: DHit lane step, startY: 0, startVal: 0 }
    if shift then
      let base = if not lit then s.selected
                 else if elem origin s.selected then filter (_ /= origin) s.selected
                 else s.selected <> [ origin ]
      in H.put s { selected = base, dragging = Just press, dragSub = Just sid, paint = Just (Selecting base) }
    else if lit then
      H.put s { dragging = Just press, dragSub = Just sid, paint = Just Undecided }
    else
      H.put (modRhythmAt s.fixedSel (P.modifyCell lane step (P.addIn (pressLayer s) editVel)) s)
        { selected = [], dragging = Just press, dragSub = Just sid, paint = Just Painting }
  -- Painting and erasing go along the origin's row only: a vertical drag on a
  -- hit crosses into the rows above and below, and must not erase them. A
  -- selection rectangle takes any cell.
  PaintOver lane step -> do
    st <- H.get
    case st.dragging, st.paint of
      Just { kind: DHit lane0 step0 }, Just (Selecting base) ->
        let inRect sp = between (min lane0 lane) (max lane0 lane) sp.lane && between (min step0 step) (max step0 step) sp.step
            steps = maybe 0 _.steps (selectedPattern st)
            rect = filter (litIn (pressLayer st) st) (filter inRect (do
                     l <- range 0 (P.kitSize - 1)
                     t <- range 0 (steps - 1)
                     pure { lane: l, step: t }))
        in H.modify_ _ { selected = base <> filter (\sp -> not (elem sp base)) rect }
      Just { kind: DHit lane0 step0 }, Just mode | lane == lane0 && step /= step0 ->
        let set f = modRhythmAt st.fixedSel (P.modifyCell lane step f)
            layer = pressLayer st
            add = P.addIn layer editVel
            remove = P.removeIn layer
        in case mode of
          Painting -> H.modify_ \s -> if litIn layer s { lane, step } then s else set add s
          Undecided -> H.modify_ \s -> (set remove (modRhythmAt s.fixedSel (P.modifyCell lane0 step0 remove) s))
            { paint = Just Erasing, selected = [] }
          Erasing -> H.modify_ \s -> if litIn layer s { lane, step } then set remove s else s
          _ -> pure unit
      _, _ -> pure unit
  SetCellVel d -> do
    H.modify_ (modSelectedCell \c -> c { vel = clamp 1 127 (c.vel + d) })
    persistLib
  SetCellProb d -> do
    H.modify_ (modSelectedCell \c -> c { prob = clamp 0 100 (c.prob + d) })
    persistLib
  SetCellRatchet d -> do
    H.modify_ (modSelectedCell \c -> c { ratchet = clamp 1 8 (c.ratchet + d) })
    persistLib
  -- the whole group takes the condition after the first hit's
  CycleCellCond -> do
    st <- H.get
    for_ (head st.selected >>= \sp -> map (\p -> P.cycleCond (P.cellAt p sp.lane sp.step).cond) (selectedPattern st)) \cond -> do
      H.modify_ (modSelectedCell _ { cond = cond })
      persistLib
  RytmKeyUp e -> for_ (KE.fromEvent e) \ke -> do
    st <- H.get
    when ((KE.key ke == "f" || KE.key ke == "F") && st.fillHeld) do
      handleAction (SetFill false)
  -- A selection is of hits as the grid showed them, so it goes with the view.
  SetFill on -> do
    st <- H.get
    when (on /= st.fill) do
      H.modify_ _ { fill = on, selected = [], fillHeld = false }
      pushFill
  ToggleFillMute lane -> do
    H.modify_ \s -> modRhythmAt s.fixedSel (P.toggleFillMute lane) (thawed s)
    persistLib
  ToggleMute lanes -> do
    H.modify_ \s ->
      let on = not (all (Kit.muted s.mutes) lanes)
      in s { mutes = foldl (\m l -> if Kit.muted m l == on then m else Kit.toggleMute l m) s.mutes lanes }
    pushMutes
  ClearSelected -> do
    H.modify_ \s -> (modSelectedCell (P.removeIn (fillShown s)) s) { selected = [] }
    persistLib
  -- The selection's keys (AC, 2026-10-14), unless a field has the focus:
  -- ⌫ clears the selected hits, ← and → move them a step (round the end),
  -- ⌘C copies them, ⌘V pastes the copy at the cursor, Esc deselects.
  RytmKey e -> for_ (KE.fromEvent e) \ke -> unless (targetIsField e) do
    st <- H.get
    let has = not (null st.selected) && isNothing st.scratchFixed
        command = KE.metaKey ke || KE.ctrlKey ke
        take' act = do
          liftEffect (E.preventDefault e)
          act
    case KE.key ke of
      -- F held is the fill, as long as it is held (the FILL button latches it)
      k | (k == "f" || k == "F") && not command && not (KE.altKey ke) && not (KE.repeat ke) && not st.fill -> take' do
        handleAction (SetFill true)
        H.modify_ _ { fillHeld = true }
      k | has && not command && (k == "Backspace" || k == "Delete") -> take' (handleAction ClearSelected)
      "ArrowLeft" | has && not command -> take' (moveSelection (-1))
      "ArrowRight" | has && not command -> take' (moveSelection 1)
      "Escape" | has -> take' (H.modify_ _ { selected = [] })
      k | command && (k == "c" || k == "C") && has -> take' do
        for_ (selectedPattern st) \p ->
          let first = fromMaybe 0 (minimum (map _.step st.selected))
          in H.modify_ _ { copied = map (\sp -> { lane: sp.lane, step: sp.step - first, cell: P.cellAt p sp.lane sp.step }) st.selected }
      k | command && (k == "v" || k == "V") && not (null st.copied) -> take' do
        H.modify_ \s0 ->
          let s = thawed s0
              at = maybe 0 _.step s.cursor
              steps = maybe 0 _.steps (selectedPattern s)
              landed = filter (\c -> c.step < steps) (map (\c -> c { step = c.step + at }) s.copied)
          in (foldl (\acc c -> modRhythmAt acc.fixedSel (P.modifyCell c.lane c.step (const c.cell)) acc) s landed)
               { selected = map (\c -> { lane: c.lane, step: c.step }) landed }
        persistLib
      _ -> pure unit
  -- The rhythm's length (AC, 2026-10-14): a pick repeats it into the new
  -- bars, a nudge adds or drops one silent step. A selection past the end
  -- goes with the steps.
  SetLength n -> resizeRhythm (P.extendTo n)
  NudgeLength d -> do
    st <- H.get
    for_ (selectedPattern st) \p -> resizeRhythm (P.resizeTo (p.steps + d))
  -- a fresh empty rhythm, selected and UNFOLDED so all 16 lanes show.
  NewPattern -> do
    H.modify_ \s ->
      let n = length s.presets
          p = P.emptyPattern ("pattern " <> show (length (rhythmEntries s) + 1)) 32
      in s { presets = s.presets <> [ presetOfRhythm p ]
           , active = n, fixedSel = n, unfolded = true, selected = [] }
    persistLib
  -- A lane's head was clicked: one hit of it, where the routing sends it. In
  -- Atlantis the rig plays it (`balistes-hit`), through the table it holds, so
  -- the FH-2's gates and SuperDirt's samples sound too; in Solo this page does,
  -- as it plays its own steps.
  HearLane lane -> do
    st <- H.get
    mode <- liftEffect TStore.load
    case mode, st.binnacle of
      Just Atlantis, Just bin ->
        liftEffect $ Transport.send (Binnacle.socket bin) ("balistes-hit " <> show lane <> " 110")
      _, _ ->
        liftEffect $ emitHit st.outs (RO.soloDrumRouting st.outs st.routing kitNotes) 125.0 0.0
          (P.laneNote lane) 120.0 110 1
    liftEffect $ geodeHit st.routing 125.0 0.0 (P.laneNote lane) 120.0 110 1
  PushBalistes -> do
    -- The routing table first, so the handoff's first hit already goes where
    -- the table says.
    pushRouting
    -- The whole pattern, encoded with the reef codec: reef_balistes_voice
    -- decodes it with the same codec and evals the same renderFixed on the
    -- absolute step, so no phase-hold is needed.
    st <- H.get
    when (st.sounding == Rig) $ for_ (activePattern st) \pat ->
      for_ st.binnacle \bin ->
        toRigVoice bin ("balistes-fixed " <> encodeFixed (P.toWire pat))
  SetClickMode m -> H.modify_ _ { clickMode = m }
  OpenLaneEdit -> H.modify_ _ { laneEditOpen = true }
  CloseLaneEdit -> H.modify_ _ { laneEditOpen = false }
  NoOp -> pure unit

-- | Say something to the rig's Balistes voice. Whatever the page says to it
-- | (a pushed beat, a stop) takes the voice off any `balistes $` line, so the
-- | page stops following that line.
toRigVoice :: forall o m. MonadAff m => Binnacle.Binnacle -> String -> H.HalogenM State Action () o m Unit
toRigVoice bin line = do
  H.modify_ _ { follow = Nothing, followQueue = [] }
  liftEffect $ Transport.send (Binnacle.socket bin) line

-- | The rhythm in view, as a `TriSnapshot`: what capture banks and what the
-- | band's glyph names. `Nothing` when no rhythm is selected.
captureTri :: State -> Maybe TriSnapshot
captureTri s = TSFixed <$> selectedPattern s

-- | Restore a `TriSnapshot` and — when rig-authoritative — push it so the rig
-- | follows (the voice swaps the rhythm in place).
-- | It restores EPHEMERALLY (scratchFixed), never touching the library. Does
-- | NOT set `identity` — the caller (`recallPreset`) parks it on the preset's text.
recallSnap :: forall o m. MonadAff m => TriSnapshot -> H.HalogenM State Action () o m Unit
recallSnap = case _ of
  TSFixed pat -> do
    -- Highlight the library chip that matches the snapshot BY NAME (the identity the
    -- user reasons about — "funk 100"), so the switcher agrees with what's playing.
    -- Playback still comes from `scratchFixed` (the frozen artefact). No match → 0.
    st <- H.get
    let idx = fromMaybe 0 (map fst (find (\(Tuple _ q) -> q.name == pat.name) (rhythmEntries st)))
    H.modify_ _ { active = idx, scratchFixed = Just pat }
    st2 <- H.get
    when (st2.sounding == Rig && isNothing st2.follow) $ for_ st2.binnacle \bin ->
      toRigVoice bin ("balistes-fixed " <> encodeFixed (P.toWire pat))
-- | Show what the rig's line plays from `now.step`: the saved rhythm its word
-- | names, as the rig plays it from that step, or a rest for `~` or a word
-- | with no rhythm (a retired Grids beat among them).
-- | The chip and the drawer's bold row follow `identity`.
showNow :: Follow.Now -> State -> State
showNow now s = case find (\p -> elem now.word (wordsOf p)) s.presets of
  Just p | Just named <- p.name, Just pat <- rhythmOfContent named p.content ->
    let idx = fromMaybe 0 (map fst (find (\(Tuple _ q) -> q.name == pat.name) (rhythmEntries s)))
    in s { active = idx, scratchFixed = Just pat, identity = Just p.content, follow = Just { from: now.step, rest: false } }
  _ -> s { identity = Nothing, follow = Just { from: now.step, rest: true } }

-- | Recall preset `i`: parse its content to a `TriSnapshot`, restore it, and park
-- | the identity chip on the preset's text (glyph SOLID; ghosts on divergence).
-- | A retired Grids beat does not parse, so recalling one does nothing (its
-- | row in the drawer says why).
recallPreset :: forall o m. MonadAff m => Int -> H.HalogenM State Action () o m Unit
recallPreset i = do
  st <- H.get
  case st.presets !! i of
    Nothing -> pure unit
    Just p -> case parseTri p.content of
      Nothing -> pure unit
      Just snap -> do
        recallSnap snap
        H.modify_ _ { identity = Just p.content }

-- | Delete preset `i` from the bank.
deletePresetAt :: Int -> State -> State
deletePresetAt i s = s { presets = fromMaybe s.presets (deleteAt i s.presets) }

-- | Project component `State` onto the persisted artefact (library + preset bank).

-- | Save the whole artefact to localStorage (library + bank + sequence). Called
-- | after any bank / sequence edit; `persistLib` layers the rig re-push on top.
persist :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
persist = do
  s <- H.modify \st -> st { presets = withWords st.presets }
  for_ s.shelf \shelf -> do
    kept <- liftEffect (Library.put shelf s.presets)
    H.modify_ _ { presets = kept }
  publishRhythms

-- | Bring the stage's copy of the named rhythms up to date with the bank: a
-- | write per new or changed one, a delete per one this page had that is gone. A bank with no
-- | rhythms is a browser that has saved none here, not one that deleted them
-- | all, so it changes nothing (as Vetula's progressions).
publishRhythms :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
publishRhythms = do
  st <- H.get
  for_ st.stageRhythms \seen -> for_ st.binnacle \bin -> do
    let now = Stage.bankRhythms st.presets
    unless (Map.isEmpty now) do
      liftEffect $ for_ (StageCopy.lines Stage.stagePrefix seen now) (Transport.send (Binnacle.socket bin))
      H.modify_ _ { stageRhythms = Just now }

-- | Save after a library edit, then re-push the active pattern to the rig.
persistLib :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
persistLib = persist *> repushFixed

-- | After a fixed-rhythm edit, re-push the active pattern to the rig so live cell /
-- | velocity / condition edits reach it. The voice swaps the pattern IN PLACE
-- | (set_pattern — no restart). Guarded on `Rig` so an edit never silently starts
-- | the rig; a no-op with no rig connected.
repushFixed :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
repushFixed = do
  st <- H.get
  when (st.sounding == Rig && isNothing st.follow) $ for_ (activePattern st) \pat ->
    for_ st.binnacle \bin ->
      toRigVoice bin ("balistes-fixed " <> encodeFixed (P.toWire pat))

-- | What the nav shows instead of a channel number: how many drum lanes are
-- | routed somewhere, and — loudly — how many have a leg whose port is missing.
-- |
-- | A leg pointing at an absent port is the silent failure this rig keeps
-- | producing: the sequence plays, the meters move, and one destination is dead.
-- | Counting them is cheap and turns it into something you can read.
routingHealth :: State -> String
routingHealth s =
  let ports = RO.portNames s.outs
      lanes = map RM.SDrumLane (range 0 15)
      legsOf src = RM.liveLegsFor s.routing src
      broken = length (filter (\l -> RM.reachOf { found: ports, rigUp: true } l.dest /= RM.Reachable)
                        (concatMap legsOf lanes))
      routed = length (filter (\src -> not (null (legsOf src))) lanes)
  in if broken > 0
       then show routed <> " lanes · " <> show broken <> " UNREACHABLE"
       else show routed <> " lanes routed"

-- | The note that names each drum lane: `canonKit` in order. Lanes are kit
-- | positions, so the note IS the lane, which is why every rhythm shares one
-- | table.
kitNotes :: Array Int
kitNotes = map _.note P.canonKit

-- | The routing table as this machine plays it, and as the rig is told to:
-- | `Reef.Routing`'s form, resolved against the ports that exist.
drumsOf :: State -> RR.DrumRouting
drumsOf st = RO.drumRouting st.outs st.routing kitNotes

-- | Tell the rig the routing table, when it is the rig that sounds. Not before
-- | MIDI access arrives: with no ports known every leg resolves to nothing,
-- | and pushing that would silence the rig.
pushRouting :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
pushRouting = do
  st <- H.get
  when (st.sounding == Rig && not (null st.outs)) $ for_ st.binnacle \bin ->
    liftEffect $ Transport.send (Binnacle.socket bin) ("balistes-routing " <> RR.encodeDrumRouting (drumsOf st))
  pushMutes
  pushFill

-- | The fill, to the rig.
pushFill :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
pushFill = do
  st <- H.get
  when (st.sounding == Rig) $ for_ st.binnacle \bin ->
    liftEffect $ Transport.send (Binnacle.socket bin) ("balistes-fill " <> if st.fill then "1" else "0")

-- | The muted lanes, to the rig, which drops their hits in every mode.
pushMutes :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
pushMutes = do
  st <- H.get
  when (st.sounding == Rig) $ for_ st.binnacle \bin ->
    liftEffect $ Transport.send (Binnacle.socket bin) ("balistes-mute " <> show st.mutes)

-- | Emit one already-resolved hit down its lane's legs, `delay0` from now for
-- | `durMs`, or, when the cell is ratcheted (n > 1), as n evenly-spaced
-- | retriggers at flat velocity. Push/ratchet/open are resolved by the caller;
-- | where it goes is `Reef.Routing.drumSends`, the function the rig voice calls.
emitHit
  :: RO.Outs -> RR.DrumRouting -> Number -> Number -> Int -> Number -> Int -> Int -> Effect Unit
emitHit outs drums stepMs delay0 note durMs velocity n =
  if n <= 1 then
    void $ RO.sendAll outs (RR.drumSends drums { note, velocity, atMs: delay0, durMs, stepMs })
  else
    let sub = stepMs / toNumber n
    in for_ (range 0 (n - 1)) \k ->
         void $ RO.sendAll outs (RR.drumSends drums
           { note, velocity, atMs: delay0 + toNumber k * sub, durMs: sub * 0.9, stepMs: sub })

-- | One hit on its lane's Geode legs (`Routing.Out.playGeodeAt`): the page's
-- | own in either mode, since no rig stands between it and its AudioWorklet,
-- | so they sound in Atlantis too, where the BEAM plays the MIDI and gates. A
-- | lane plays its kit note unless its leg names one; a ratchet is its hits.
geodeHit :: RM.Table -> Number -> Number -> Int -> Number -> Int -> Int -> Effect Unit
geodeHit tbl stepMs delay0 note durMs velocity n = for_ (findIndex (_ == note) kitNotes) \lane -> do
  now <- perfNow
  let rat = max 1 n
      sub = stepMs / toNumber rat
  for_ (range 0 (rat - 1)) \k ->
    void $ RO.playGeodeAt tbl (RM.SDrumLane lane)
      { note, velocity, atMs: now + delay0 + toNumber k * sub
      , durMs: if rat <= 1 then durMs else sub * 0.9 }

-- | Apply a function to library pattern `i` (no-op if out of range).
-- | Apply `f` to the rhythm in bank entry `i` and write it back.
-- |
-- | The write-back is where the single-source-of-truth invariant is maintained:
-- | the content is re-printed NAME-STRIPPED and any name `f` set is lifted into
-- | the envelope. So a caller may go on treating the name as a field of the
-- | pattern (as every edit path did when the library was `Array FixedPattern`)
-- | without the stored text ever growing a second, divergent copy of it.
-- |
-- | No-op when the entry is out of range or belongs to another brain — `fixedSel`
-- | now indexes the whole bank, so both are reachable states.
modRhythmAt :: Int -> (P.FixedPattern -> P.FixedPattern) -> State -> State
modRhythmAt i f s = case patternAt s i of
  Nothing -> s
  Just pat ->
    let pat' = f pat
    in s { presets = fromMaybe s.presets (modifyAt i (setRhythm pat') s.presets) }
  where
  setRhythm pat' p = p
    { content = rhythmContent pat'
    , name = if pat'.name == "" then Nothing else Just pat'.name
    }

-- | A fresh bank entry holding one rhythm, named from the pattern.
presetOfRhythm :: P.FixedPattern -> Preset
presetOfRhythm p = newPreset (rhythmContent p) (if p.name == "" then Nothing else Just p.name)

-- | Apply a function to the selected cell of the active fixed rhythm.
-- | A recalled rhythm plays as a frozen snapshot (`scratchFixed`), so the banked
-- | preset it came from is never changed behind your back. Editing it used to
-- | do nothing at all, silently. Now the first edit makes it a library rhythm of
-- | its own, named as the recalled one plus " (edited)", selected and sounding,
-- | and the edit lands on that.
thawed :: State -> State
thawed s = case s.scratchFixed of
  Nothing -> s
  Just pat ->
    let
      n = length s.presets
      copy = pat { name = (if pat.name == "" then "rhythm" else pat.name) <> " (edited)" }
    in
      s { presets = s.presets <> [ presetOfRhythm copy ]
        , active = n, fixedSel = n, scratchFixed = Nothing, selected = [] }

resizeRhythm :: forall o m. MonadAff m => (P.FixedPattern -> P.FixedPattern) -> H.HalogenM State Action () o m Unit
resizeRhythm f = do
  H.modify_ \s0 ->
    let s = modRhythmAt s0.fixedSel f (thawed s0)
        steps = maybe 0 _.steps (selectedPattern s)
    in s { selected = filter (\c -> c.step < steps) s.selected }
  persistLib

modSelectedCell :: (P.Cell -> P.Cell) -> State -> State
modSelectedCell f s
  | isNothing s.scratchFixed = foldl (\acc sp -> modRhythmAt acc.fixedSel (P.modifyCell sp.lane sp.step f) acc) s s.selected
  | otherwise = s

-- | A key typed into a field (the lane editor) is the field's.
targetIsField :: E.Event -> Boolean
targetIsField e = case E.target e of
  Just t -> isJust (HInput.fromEventTarget t) || isJust (HTextArea.fromEventTarget t)
  Nothing -> false

-- | Does a hit sound at this cell of the selected rhythm, as the grid shows
-- | it (with the fill, or without)?
litAt :: State -> Spot -> Boolean
litAt s = litIn (fillShown s) s

-- | Does a hit sound at this cell with the fill on (true) or off?
litIn :: Boolean -> State -> Spot -> Boolean
litIn layer s sp = maybe false (\p -> P.soundsAt layer p sp.lane sp.step) (selectedPattern s)

-- | The layer the press under way edits (what FILL showed when it began).
pressLayer :: State -> Boolean
pressLayer s = fromMaybe (fillShown s) s.pressFill

-- | Move the selected hits `d` steps, round the end of the rhythm; what they
-- | land on is written over.
moveSelection :: forall o m. MonadAff m => Int -> H.HalogenM State Action () o m Unit
moveSelection d = do
  H.modify_ \s -> case selectedPattern s of
    Nothing -> s
    Just p ->
      let moved sp = sp { step = (sp.step + d + p.steps) `mod` p.steps }
          held = map (\sp -> { to: moved sp, cell: P.cellAt p sp.lane sp.step }) s.selected
          cleared = foldl (\acc sp -> modRhythmAt acc.fixedSel (P.modifyCell sp.lane sp.step (const P.emptyCell)) acc) s s.selected
      in (foldl (\acc h -> modRhythmAt acc.fixedSel (P.modifyCell h.to.lane h.to.step (const h.cell)) acc) cleared held)
           { selected = map _.to held }
  persistLib

-- ---------------------------------------------------------------------------
-- Timers / drag plumbing (mirrors Odonus)
-- ---------------------------------------------------------------------------

frameTimer :: forall m. MonadAff m => m (HS.Emitter Action)
frameTimer = liftEffect do
  { emitter, listener } <- HS.create
  _ <- setInterval 33 (HS.notify listener Frame)
  pure emitter

setupDrag :: forall o m. MonadAff m => H.HalogenM State Action () o m H.SubscriptionId
setupDrag =
  H.subscribe $ HS.makeEmitter \emit -> do
    moveFn <- eventListener \e -> case ME.fromEvent e of
      Just me -> emit (DragMove (ME.clientY me))
      Nothing -> pure unit
    upFn <- eventListener \_ -> emit DragEnd
    target <- Window.toEventTarget <$> window
    addEventListener (EventType "mousemove") moveFn false target
    addEventListener (EventType "mouseup") upFn false target
    pure do
      removeEventListener (EventType "mousemove") moveFn false target
      removeEventListener (EventType "mouseup") upFn false target

-- ---------------------------------------------------------------------------
-- render
-- ---------------------------------------------------------------------------

-- | One surface: the nav, the RYTM band (the selected rhythm, edited in place)
-- | and the lane editor.
render :: forall m. State -> H.ComponentHTML Action () m
render s =
  HH.div
    [ style $ "position:fixed;top:var(--tf-bar);left:var(--tf-left,0px);right:var(--tf-right,0px);bottom:0;display:flex;flex-direction:column;"
        <> "user-select:none;-webkit-user-select:none;background:#b7b1a0;font-family:Georgia,serif" ]
    [ navBar s
    -- The bands, full width. Patterns are combined in Limulus (AC,
    -- 2026-10-04), its drawer on the right of the page (the shared bar).
    -- ASSEMBLE, the old right column, went when named beats came (2026-10-05).
    , HH.div
        [ style "flex:1 1 auto;min-height:0;display:flex;align-items:stretch" ]
        [ HH.div
            [ style "flex:1 1 auto;min-width:0;overflow-y:auto;display:flex;flex-direction:column;gap:10px;padding:10px 14px 14px" ]
            [ rytmBand s ]
        ]
    , laneEditModal s
    ]

-- | The lane rendered as a SCORE — each step's alias drawn as its glyph pair
-- | rather than its three-word name.
-- |
-- | This is the answer to "I want to write `<0 2> 1`" without paying for it in
-- | stability (AC, 2026-08-06). Slot numbers would be terse but renumber on every
-- | delete, silently changing what a saved arrangement plays; glyph aliases are
-- | content-derived, so identical state always yields the identical name. Keeping
-- | aliases as the SOURCE and drawing them as glyphs gets the glanceable score
-- | without the hazard — the text stays verbose, the reading does not.
laneScore :: forall m. State -> H.ComponentHTML Action () m
laneScore s =
  let steps = parseLane s.lane
  in if null steps then HH.text ""
     else HH.div
       [ style "display:flex;align-items:center;gap:9px;flex-wrap:wrap;margin-top:9px;padding:7px 9px;border-radius:6px;background:#00000008" ]
       (map stepGlyphs steps)
  where
  stepGlyphs step = case step.form of
    FRest -> HH.span [ style "font-family:'SF Mono',Menlo,monospace;font-size:12px;color:#a09a88" ] [ HH.text "~" ]
    FName n -> aliasGlyphs n
    -- an alternation reads as its members inside angle brackets, so the shape of
    -- `<a b> c` survives into the score.
    FAlt inner ->
      HH.span [ style "display:inline-flex;align-items:center;gap:5px" ]
        ( [ bracket "⟨" ] <> map aliasGlyphs inner <> [ bracket "⟩" ] )
  bracket t = HH.span [ style "font-family:'SF Mono',Menlo,monospace;font-size:12px;color:#a09a88" ] [ HH.text t ]
  -- An atom only resolves if it matches a BANKED snapshot's alias (`recallAlias`
  -- matches the bank, nothing else). Anything else — a rhythm's name, a typo, a
  -- snapshot since deleted — is drawn as its raw text with a `?`, because the
  -- alternative is what bit us: a token that silently renders as blank glyphs and
  -- is silently skipped at play time.
  aliasGlyphs a =
    if a == "~" then bracket "~"
    else if any (\p -> presetAlias p == a) s.presets then
      let g = G.glyphFromAlias a
      in HH.span [ HP.title a, style "display:inline-flex;align-items:center;gap:2px" ]
           (faIcons g)
    else
      HH.span
        [ HP.title (a <> " — not a banked snapshot, so this step will not resolve")
        , style "font-family:'SF Mono',Menlo,monospace;font-size:10px;color:#a8562f;white-space:nowrap" ]
        [ HH.text (a <> " ?") ]

-- One banked snapshot as a click-to-insert glyph pair. Inserting writes the ALIAS
-- (quoted) into the lane — the stable, content-derived name — while what you click
-- and read is the glyph.
-- | One banked beat as its 2-glyph. What clicking does depends on `clickMode`:
-- | AUDITION plays it (select a rhythm, recall another brain's capture — the same
-- | split the bank list uses), ASSEMBLE appends its token to the lane.
-- |
-- | The index is the bank position, which is what selection and recall address.
presetToken :: forall m. State -> Int -> Preset -> H.ComponentHTML Action () m
presetToken s i p =
  let alias = presetAlias p
      g = G.glyphFromAlias alias
      auditioning = s.clickMode == Audition
      act = if auditioning
              then (if isRhythm p then SelectPattern i else RecallPreset i)
              else InsertLaneToken alias
  in HH.button
      [ HE.onClick \_ -> act
      , HP.title (fromMaybe alias p.name
          <> (if auditioning then " — play it" else " — append to the lane"))
      , style $ "display:flex;align-items:center;gap:3px;padding:3px 8px;border:1px solid #a8a392;"
          <> "border-radius:5px;cursor:pointer;background:#f3f1e8" ]
      (faIcons g)

-- One click-to-insert token.
laneToken :: forall m. String -> H.ComponentHTML Action () m
laneToken name =
  HH.button
    [ HE.onClick \_ -> InsertLaneToken name
    , HP.title ("append to the lane: " <> name)
    , style $ "padding:3px 9px;border:1px solid #a8a392;border-radius:5px;cursor:pointer;"
        <> "font-family:'SF Mono',Menlo,monospace;font-size:10px;color:#3f3c33;background:#f3f1e8" ]
    [ HH.text name ]

-- The secondary nav, same shape as Vetula's and Odonus's: controls hard left
-- under the shell's transport, status right. No stage tabs — Balistes has one
-- surface, and what used to be its tabs is now the ghosting on the bands.
navBar :: forall m. State -> H.ComponentHTML Action () m
navBar s =
  HH.div
    [ style $ "flex:0 0 auto;display:flex;align-items:center;gap:10px;padding:5px 14px;"
        <> "background:linear-gradient(#cdc7b6,#c4bead);border-bottom:1px solid #00000014" ]
    ( [ HH.div [ style "flex:1 1 auto;min-width:8px" ] []
      , navReadout ("bar " <> show s.clockBar <> " · " <> pad2 (s.playStep + 1) <> "/32")
      ] <> (if Web.onTheWeb then [] else [ navReadout (routingHealth s), navReadout s.midiName ]) )

-- | **The band's live glyph** (AC, 2026-08-07): the content glyph of the
-- | rhythm in view, recomputed every render, so identical state always shows
-- | the identical pair.
-- |
-- | Gold = this exact content is not banked; grey = it is. Click banks it, so the
-- | glyph is the name the thing WILL have, shown before you commit to it — the
-- | gesture is recognition rather than naming.
bandGlyph :: forall m. State -> H.ComponentHTML Action () m
bandGlyph s = case printTri <$> captureTri s of
  Nothing -> HH.text ""
  Just text ->
    let g = G.glyphOf text
        banked = isJust (indexOfContent text s.presets)
    in HH.button
        [ HE.onClick \_ -> BankNow
        , HP.title (if banked then "this exact state is banked under this glyph"
                              else "unsaved — click to bank this state under its glyph")
        , style $ "display:flex;align-items:center;gap:5px;padding:2px 8px;border-radius:5px;cursor:pointer;"
            <> "font-family:Georgia,serif;font-size:10px;"
            <> (if banked then "border:1px solid #00000018;background:#00000006;color:#8a8676"
                          else "border:1px solid #c9a23a;background:#fbf3df;color:#7a5c00") ]
        [ HH.span [ style "display:inline-flex;align-items:center;gap:3px" ]
            (faIcons g)
        , HH.text (if banked then "banked" else "bank")
        ]

navReadout :: forall m. String -> H.ComponentHTML Action () m
navReadout txt =
  HH.span [ style "font-family:'SF Mono',Menlo,monospace;font-size:9px;color:#5a5648;white-space:nowrap" ]
    [ HH.text txt ]

-- ---------------------------------------------------------------------------
-- The bands
-- ---------------------------------------------------------------------------

-- The band: a header (its name, which plays the selected rhythm when clicked,
-- and its inline controls) over the grid.
rytmBand :: forall m. State -> H.ComponentHTML Action () m
rytmBand s =
  HH.div
    [ style "flex:0 0 auto;border-radius:9px;border:1px solid #00000026;background:linear-gradient(#dcd8c9,#d2cdbe);padding:8px 12px 10px" ]
    [ HH.div [ style "display:flex;align-items:center;gap:12px;margin-bottom:7px;flex-wrap:wrap" ]
        ( [ HH.button
              [ HE.onClick \_ -> SelectPattern s.fixedSel
              , HP.title "play the selected rhythm"
              , style $ "display:flex;align-items:center;gap:7px;border:none;background:none;cursor:pointer;padding:0;"
                  <> engrave <> ";font-size:12px;letter-spacing:0.14em;color:#3f3c33" ]
              [ HH.span [ style "width:8px;height:8px;border-radius:50%;background:#b8975a;box-shadow:0 0 6px #b8975a" ] []
              , HH.text "RYTM"
              ]
          , bandGlyph s
          ] <> extras )
    , case selectedPattern s of
        Nothing -> HH.div [ style $ engrave <> ";font-size:9px;opacity:0.5" ] [ HH.text "NO RHYTHM SELECTED — OPEN PRESETS." ]
        Just pat -> HH.div [ style "width:100%" ] [ fixedSvg s pat ]
    ]
  where
  extras =
    -- Its name is given and changed in the Library drawer (double-click),
    -- the one place a beat is named, so the drag carries what the row says.
    [ HH.span [ style "font-family:Georgia,serif;font-size:12px;color:#1c1a12;min-width:80px" ]
        [ HH.text (maybe "" _.name (selectedPattern s)) ]
    -- UNFOLD (was EDIT, AC 2026-10-22): it only ever drew the empty lanes;
    -- the grid edits whether it is on or not
    , armBtn "UNFOLD" s.unfolded ToggleUnfold
    , armBtn "+ NEW" false NewPattern
    -- lit while FILL is shown: the player's own, or a fill line filling now
    -- (the grid shows and edits that layer too); a press sets the player's
    , armBtn "FILL" (fillShown s) (SetFill (not s.fill))
    , maybe (HH.text "") lengthControl (selectedPattern s)
    , cellStrip s
    ]

-- ---------------------------------------------------------------------------
-- The lane editor
-- ---------------------------------------------------------------------------

-- | The lane EDITOR — a full-size surface for writing the tidal expression of a
-- | combined beat, with the notation guide right there. Same shape as Vetula's
-- | sequence editor (`Vetula.App.perfEditModal`): title, the expression, a live
-- | reading of it, click-to-use examples, and the grammar beside the field so the
-- | notation is learnable where it is used rather than in a doc.
-- |
-- | The ASSEMBLE panel keeps its inline box for quick edits; this is where you
-- | compose. Both write the same `lane`, so there is one source of truth and no
-- | commit step — `SetLane` already raises `LaneEdited` to the shell, which owns
-- | and persists it.
-- |
-- | Backdrop and panel are SIBLINGS: nesting would
-- | need the panel to stop click propagation, which needs an Effect-carrying
-- | no-op action. Siblings get the same behaviour with no plumbing.
laneEditModal :: forall m. State -> H.ComponentHTML Action () m
laneEditModal s =
  if not s.laneEditOpen then HH.text ""
  else
    HH.div [ style "position:fixed;inset:0;z-index:60" ]
      [ HH.div
          [ style "position:absolute;inset:0;background:#00000055"
          , HE.onClick \_ -> CloseLaneEdit ]
          []
      , HH.div
          [ style $ "position:absolute;top:50%;left:50%;transform:translate(-50%,-50%);"
              <> "width:720px;max-width:94vw;max-height:86vh;overflow-y:auto;border-radius:10px;"
              <> "background:linear-gradient(#f6f2e8,#efe9db);border:1px solid #a8a392;"
              <> "box-shadow:0 14px 48px #00000044;padding:20px 24px" ]
          [ HH.div [ style "display:flex;align-items:baseline;justify-content:space-between;margin-bottom:14px" ]
              [ HH.span [ style $ engrave <> ";font-size:13px;letter-spacing:0.16em;color:#3f3c33" ]
                  [ HH.text "BEAT EXPRESSION" ]
              , HH.button
                  [ HE.onClick \_ -> CloseLaneEdit
                  , style "border:none;background:none;color:#8a8676;font-size:16px;cursor:pointer;line-height:1" ]
                  [ HH.text "✕" ]
              ]
          , HH.textarea
              [ HP.value s.lane
              , HE.onValueInput SetLane
              , HP.placeholder "\"lo house 110\" <\"trap 140\" ~>"
              , style $ "width:100%;box-sizing:border-box;height:120px;resize:vertical;padding:9px 11px;"
                  <> "border:1px solid #a8a392;border-radius:6px;background:#f3f1e8;"
                  <> "font-family:\'SF Mono\',Menlo,monospace;font-size:13px;line-height:1.6;color:#1c1a12" ]
          -- The same score the panel draws, so what you are typing is read back as
          -- glyphs immediately — an unresolvable atom shows as `name ?` rather
          -- than silently doing nothing at play time.
          , laneScore s
          , HH.div [ style $ engrave <> ";font-size:8px;opacity:0.6;margin:9px 0 14px;line-height:1.6" ]
              [ HH.text ("NOW: " <> (if s.laneReadout == "" then "—" else s.laneReadout)) ]
          , modalSection "BEATS" "click to append — every banked beat"
              (HH.div [ style "display:flex;gap:5px;flex-wrap:wrap" ]
                (if null s.presets
                   then [ HH.span [ style $ engrave <> ";font-size:8px;opacity:0.5" ] [ HH.text "NOTHING BANKED YET" ] ]
                   else mapWithIndex (\i p -> presetToken (s { clickMode = Assemble }) i p) s.presets))
          , modalSection "STRUCTURE" "rests, alternation, transform stacks"
              (HH.div [ style "display:flex;gap:5px;flex-wrap:wrap" ]
                (map laneToken [ "~", "<", ">" ]))
          , modalSection "EXAMPLES" "click to replace the expression"
              (HH.div [ style "display:flex;gap:5px;flex-wrap:wrap" ]
                (map exampleChip laneExamples))
          , modalSection "NOTATION" "one step per token; steps divide the macro-cycle"
              (HH.div [ style "display:grid;grid-template-columns:auto 1fr;gap:4px 14px;font-size:11px;color:#55503f" ]
                (concatMap guideRow laneGuide))
          ]
      ]
  where
  exampleChip ex =
    HH.button
      [ HE.onClick \_ -> SetLane (fst ex)
      , HP.title (snd ex)
      , style $ "padding:3px 9px;border:1px solid #a8a392;border-radius:5px;cursor:pointer;"
          <> "font-family:\'SF Mono\',Menlo,monospace;font-size:10px;color:#3f3c33;background:#f3f1e8" ]
      [ HH.text (fst ex) ]
  guideRow g =
    [ HH.span [ style "font-family:\'SF Mono\',Menlo,monospace;color:#3f3c33" ] [ HH.text (fst g) ]
    , HH.span [] [ HH.text (snd g) ]
    ]

-- | Worked expressions, in the order you would meet them. The fourth is AC\'s
-- | motivating example — four bars of one beat, a bar of another, a fill every
-- | other cycle — which the grammar already expresses at bars-per-step 1.
laneExamples :: Array (Tuple String String)
laneExamples =
  [ Tuple "a b" "two beats, one per step"
  , Tuple "a ~ b ~" "with rests between them"
  , Tuple "<a b> c" "alternates a and b on successive cycles"
  , Tuple "a a a a b <~ c>" "four of a, then b, then c every other cycle"
  ]

laneGuide :: Array (Tuple String String)
laneGuide =
  [ Tuple "name" "a banked beat, by its glyph alias (click one above)"
  , Tuple "~" "a rest — the machine goes quiet for that step"
  , Tuple "<a b>" "alternation: a different member each cycle"
  , Tuple "# verb" "a transform applied to the step (# scale)"
  ]

modalSection :: forall m. String -> String -> H.ComponentHTML Action () m -> H.ComponentHTML Action () m
modalSection label blurb body =
  HH.div [ style "margin-bottom:18px" ]
    [ HH.div [ style $ engrave <> ";font-size:9px;color:#8a8676;border-bottom:1px solid #00000014;padding-bottom:4px;margin-bottom:9px" ]
        [ HH.text label ]
    , HH.div [ style $ engrave <> ";font-size:8px;opacity:0.6;margin-bottom:9px" ] [ HH.text blurb ]
    , body
    ]

-- | Is this bank entry a RYTM rhythm (clicking it selects it for editing)
-- | rather than a captured moment (clicking it restores that state)?
isRhythm :: Preset -> Boolean
isRhythm p = isJust (rhythmOfContent (fromMaybe "" p.name) p.content)

pad2 :: Int -> String
pad2 n = if n < 10 then "0" <> show n else show n

-- The identity-chip view Balistes reports to the shell's six-machine status board:
-- the glyph of the parked identity + whether the live state has diverged from it
-- (per docs/DESIGN-scene-modal.md). `Nothing` when nothing is parked (empty). The
-- glyph is content-hashed from the parked snapshot's canonical text; divergence is
-- just "the live capture no longer equals the parked identity".
chipViewOf :: State -> Maybe G.ChipView
chipViewOf s = case s.identity of
  Nothing -> Nothing
  Just text -> Just { glyph: G.glyphOf text, diverged: (printTri <$> captureTri s) /= Just text }





