-- | **The Atlantis dashboard**: one page for the rig as a whole.
-- | See `docs/kb/plans/dashboard.md`.
-- |
-- | First build, the three parts AC marked core:
-- |
-- |   * **transport and mode** (1a–1d): which machines are open, each one's play
-- |     and stop, the tempo and Link, Solo/Atlantis for every page, Hush;
-- |   * **routing** (2a): the whole table, every source, in one place;
-- |   * **status and stage** (3a, 4a): the rig link, and each machine's preset.
-- |
-- | It reaches the machines' pages over the tab bus (`Binnacle.TabBus`), which
-- | needs no rig, and the mode through the shared store. It has its own rig socket
-- | for the clock, Hush and auditioning a leg. It plays nothing itself.
-- |
-- | Each machine keeps its nameplate from the identity study: its own colour,
-- | face and fish. Everything else is standard, and styled by `dashboard.html`.
-- |
-- | One page, the chart, with its lenses at their own addresses (`#atlantis`
-- | for the X-ray, `#storage`) and the routing grid opened over it at `#routing`
-- | (one grid since 2026-12-12), so the table is not the first thing seen; see the plan.
module Triggerfish.Dashboard
  ( component
  ) where

import Reef.Vetula.VoiceName (voiceLetter)
import Prelude

import Triggerfish.Web as Web

import Binnacle as Binnacle
import Binnacle.Clock as Clock
import Binnacle.Midi as Midi
import Binnacle.Time (dateNow)
import Binnacle.Transport as Transport
import Data.Array (elem, filter, find, foldl, nubEq, null)
import Data.Array as Array
import Data.Int as Int
import Data.String (Pattern(..), stripPrefix)
import Data.String as String
import Data.Foldable (for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe, isJust)
import Data.Traversable (traverse)
import Data.Number as Number
import Effect.Aff (Aff, Milliseconds(..), attempt, delay)
import Foreign.Object as Object
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Effect.Timer (setInterval)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Core (AttrName(..))
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Subscription as HS
import Triggerfish.Fish as Fish
import Web.Event.Event (preventDefault)
import Halogen.Query.Event (eventListener)
import Web.HTML (window)
import Web.HTML.Window as Window
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Vetula.SvgCoord (isFormField)
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.KeyboardEvent.EventTypes as KET
import Triggerfish.Flow as Flow
import Triggerfish.Bosun as Bosun
import Triggerfish.LimulusEngine as LimulusEngine
import Simple.JSON (readJSON)
import Data.Either (hush)
import Triggerfish.BackgroundOpen as BackgroundOpen
import Triggerfish.Capture.RigLoops as RigLoops
import Data.Tuple (Tuple(..))
import Triggerfish.Flow.View as FlowView
import Triggerfish.RigChecks as RigChecks
import Triggerfish.Route as Route
import Triggerfish.Router as Router
import Triggerfish.Routing.Matrix as Matrix
import Triggerfish.Routing.Folds as RoutingFolds
import Reef.Route as HarmonyRoute
import Triggerfish.Routing.Edit as RE
import Triggerfish.Routing.Model as RM
import Vetula.StageCards as StageCards
import Triggerfish.Routing.Out as RO
import Triggerfish.Routing.VetulaSync as VetulaSync
import Triggerfish.Geode as Geode
import Triggerfish.Geode.Mix as Mix
import Triggerfish.Geode.Mixer as Mixer
import Triggerfish.Geode.Panels (Panels)
import Triggerfish.Geode.Panels as GeodePanels
import Triggerfish.Geode.Rack as Rack
import Triggerfish.Geode.Firmware (firmwareLabel)
import Triggerfish.Geode.Synth (Synth)
import Triggerfish.Geode.Instruments as Instruments
import Triggerfish.Geode.Synth as Synth
import Triggerfish.Routing.Store as RStore
import Triggerfish.SampleSets (SampleSet)
import Triggerfish.SampleSets as SampleSets
import Binnacle.TabBus as Bus
import Triggerfish.Transport (Mode(..))
import Triggerfish.Transport.Store as TransportStore
import Triggerfish.Tempo as Tempo
import Triggerfish.LinkHealth as LinkHealth
import Triggerfish.TempoWidget as TempoWidget

-- | A machine as the dashboard knows it: its slot, its nameplate, and where its
-- | page is. `playable` is false for Quadrat, whose "playing" is a capture
-- | being armed: the dashboard shows it but must not start a take or cut one.
type Machine =
  { slot :: String
  , name :: String
  , href :: String
  , target :: String
  , playable :: Boolean
  }

-- | The machines on the chart. On the web (trigger-fish.app) only those that
-- | make music with no rig.
machines :: Array Machine
machines =
  if Web.onTheWeb then filter (\m -> m.slot `elem` [ "odonus", "vetula", "melichthys" ]) everyMachine
  else everyMachine

everyMachine :: Array Machine
everyMachine =
  [ { slot: "odonus", name: "Odonus", href: "/odonus.html", target: "atlantis-odonus", playable: true }
  , { slot: "vetula", name: "Vetula", href: "/vetula.html", target: "atlantis-vetula", playable: true }
  -- Odonus's heads over one drawn line; its page plays it in either mode
  , { slot: "melichthys", name: "Melichthys", href: "/melichthys.html", target: "atlantis-melichthys", playable: true }
  , { slot: "balistes", name: "Balistes", href: "/balistes.html", target: "atlantis-balistes", playable: true }
  , { slot: "selene", name: "Selene", href: "/selene.html", target: "atlantis-selene", playable: true }
  , { slot: "conspicillum", name: "Conspicillum", href: "/conspicillum/", target: "atlantis-conspicillum", playable: true }
  , { slot: "quadrat", name: "Quadrat", href: "/quadrat.html", target: "atlantis-quadrat", playable: false }
  -- Not a machine but the editor that plays them; it hushes rather than stops.
  , { slot: "limulus", name: "Limulus", href: "/limulus/", target: "atlantis-limulus", playable: false }
  ]

-- | A tab that has not been heard from for this long is taken to be closed.
-- | The shells announce every 1.5 s, but a browser slows a background tab's
-- | timers to once a minute after a few minutes, so silence is a poor sign of
-- | a closed tab. A closing page says `Bye`; this is only the fallback for one
-- | that could not (a crash, a killed browser).
openWindowMs :: Number
openWindowMs = 90000.0

type Heard = { state :: Bus.MachineState, at :: Number }


-- | The hash names the routing grid: `#routing`, and the three it was until
-- | 2026-12-12 (`#notes`, `#drums`, `#continuo`), so old bookmarks still open
-- | it.
isRoutingHash :: String -> Boolean
isRoutingHash h = h `elem` [ "routing", "notes", "drums", "continuo" ]

type State =
  { mode :: Mode
  , now :: Number
  , heard :: Map String Heard
  , rig :: Maybe Binnacle.Binnacle
  , rigUp :: Boolean
  , tempo :: Number
  , locked :: Boolean
  -- the free-run tempo (Triggerfish.Tempo), what the pages keep off the rig
  , freeTempo :: Number
  -- when this page's free run began, so its beats keep time at a new tempo
  , freeT0 :: Number
  -- the tempo widget's reading (Triggerfish.TempoWidget), written only when
  -- what it draws changes
  , clock :: Maybe TempoWidget.Reading
  -- the Link session's health, from the rig's `link` frame (Diaphus's peer
  -- count, and each receiver's refused anchors), and this page's own refusals
  , link :: Maybe LinkHealth.LinkHealth
  , pageRefused :: Int
  , bus :: Maybe Bus.Bus
  , table :: RM.Table
  , ports :: Array String
  , sampleSets :: Array SampleSet
  , hot :: Maybe String      -- the machine hovered on the chart
  , router :: Router.Router  -- the harmony routes, as the rig's stage holds them
  -- the notes or drums matrix, when open, its picked cell and lit column
  , matrix :: Boolean
  -- what the routing grid has folded, by hand (`Routing.Folds`)
  , routingFolds :: Object.Object Boolean
  , pick :: Maybe Matrix.Pick
  , focus :: Maybe String
  , sheet :: Maybe String
  , foldDrums :: Boolean
  -- this browser's Geode synths (Triggerfish.Geode.Synth), and every
  -- firmware's params as geode-web lists them, for the synths' sheets
  , synths :: Array Synth
  , geodePanels :: Panels
  -- the Geode mixer (Triggerfish.Geode.Mixer), when open: the stored mix,
  -- and the last meter frame from each page that sounds Geode
  , mixerOpen :: Boolean
  -- the effects' settings over the chart (a click on an effect's box, or E)
  , fxOpen :: Boolean
  -- the level each Geode send had when a click on the band turned it off,
  -- by "synth/delay", "synth/reverb" or "delay/reverb": a click turns it
  -- back on at that level. For this session only.
  , sendLevels :: Map String Number
  , mix :: Mix.Mix
  , meters :: Array Mixer.Heard
  -- the Vetula routing last written to the stage (`vetula/routing`)
  , vetulaSent :: Maybe String
  -- the chart's switches: Diaphus drawn on the rig's MIDI path, and every
  -- machine opened into its voices
  , relays :: Boolean
  , allVoices :: Boolean
  -- the marks the rig keeps, per machine (`loops` frames), for the starfish
  , rigLoops :: Map String (Array RigLoops.RigMark)
  -- Vetula's cards on the stage (`vetula/vN`), once the rig has said
  , stageCards :: Maybe (Map Int String)
  -- the Atlantis group as Bosun last said, Nothing while out of reach
  , bosun :: Maybe Bosun.Health
  -- the chart's X-ray (`#atlantis`, once the Atlantis page): open, the
  -- restarts asked, and whether lowering the rig waits on a second press
  , lens :: FlowView.Lens
  , asked :: Array Bosun.Asked
  , confirmingDown :: Boolean
  -- the key as a filter: kinds of line hidden, and the kind hovered
  , hidden :: Array String
  , keyHot :: Maybe String
  -- the harmony port clicked first, waiting for its other end
  , armed :: Maybe String
  -- the closed machine whose 'open ↗' a plain click has shown
  , peeked :: Maybe String
  -- what the rig says it is playing, per slot (its stage), page or no page
  , rigPlaying :: Map String Boolean
  -- the rig's checks (RigChecks), Nothing while the server is out of reach
  , doctor :: Maybe (Array RigChecks.Check)
  -- Web MIDI, kept to read the ports again (the FH-2 coming back), and
  -- whether they have been read once (so the first read is no arrival)
  , midi :: Maybe Midi.MidiAccess
  , portsRead :: Boolean
  -- the engine Limulus sends Tidal to: "architeuthis" or "ghci"
  , limulusEngine :: String
  -- what Selene has given the modular, as the rig keeps it (`selene-applied`),
  -- each bank running or silenced by a hush
  , seleneBanks :: Array SeleneBank
  }

data Action
  = Init
  | Tick
  | ClockTick
  | FromBus Bus.Msg
  | ModeStored
  | SetMode Mode
  | Command String Boolean
  | StopAll
  | LoopToggle String Int Boolean  -- a loop's starfish: start it, or stop it
  | Hush
  | RoutingStored
  | SetPorts (Array String)
  | FromHash String
  | Hover (Maybe String)
  | RigOpen
  | RigFrame String
  | NoOp
  | OpenMatrix (Maybe String)
  | FoldRouting (Array { key :: String, folded :: Boolean })
  | CloseMatrix
  | PickCell (Maybe Matrix.Pick)
  | OpenSheet (Maybe String)
  | FoldDrums Boolean
  | EditSynth Rack.SynthEdit
  | OpenMixer
  | CloseMixer
  | EditMix Mix.MixEdit
  | MixStored
  | MeterIn Mix.MeterFrame
  | SetTempo String
  | BumpTempo Tempo.Bump
  | TempoStored
  | KeyDown KeyboardEvent
  | Audition RM.Destination
  | Edits (Array RE.Edit)
  | ChartLink String String
  | ShowRelays Boolean
  | BosunPoll
  | DoctorPoll
  | GotMidi Midi.MidiAccess
  | Heal String String
  | SetLimulusEngine String
  | LimulusEngineChanged String
  | RigRestart String
  | RigControl String String
  | SynthsStored
  | Band FlowView.BandClick
  | OpenFx Boolean
  | RigGroup String
  | ConfirmDown Boolean
  | SetLens FlowView.Lens
  | KeyToggle String
  | KeyHover (Maybe String)
  | KeyAll
  | PortClick String
  | Peek String
  | CableClick String String
  | ShowAllVoices Boolean

component :: forall q i o. H.Component q i o Aff
component = H.mkComponent
  { initialState: \_ ->
      { mode: Solo, now: 0.0, heard: Map.empty, rig: Nothing, rigUp: false
      , tempo: 120.0, freeTempo: 120.0, freeT0: 0.0, clock: Nothing, link: Nothing, pageRefused: 0, locked: false, bus: Nothing
      , table: RM.defaultTable, ports: [], sampleSets: [], hot: Nothing, router: Router.initial
      , matrix: false, routingFolds: Object.empty, pick: Nothing, focus: Nothing, sheet: Nothing, foldDrums: true, synths: [], geodePanels: Object.empty, mixerOpen: false, fxOpen: false, sendLevels: Map.empty, mix: { masterDb: 0.0, limiter: true, strips: Object.empty, reverb: Mix.defaultReturn Mix.Reverb, delay: Mix.defaultReturn Mix.Delay, delayToReverb: Mix.minDb }, meters: [], vetulaSent: Nothing
      , relays: false, allVoices: false, rigLoops: Map.empty, stageCards: Nothing, bosun: Nothing
      , lens: FlowView.Flowing, asked: [], confirmingDown: false, hidden: [], keyHot: Nothing, armed: Nothing, peeked: Nothing, rigPlaying: Map.empty, doctor: Nothing, midi: Nothing, portsRead: false, limulusEngine: "architeuthis", seleneBanks: [] }
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Init }
  }

type M o = H.HalogenM State Action () o Aff

handleAction :: forall o. Action -> M o Unit
handleAction = case _ of
  Init -> do
    liftEffect Fish.install
    { emitter, listener } <- liftEffect HS.create
    _ <- H.subscribe emitter
    hash <- liftEffect Route.readHash
    handleAction (FromHash hash)
    liftEffect $ Route.onHashChange (HS.notify listener <<< FromHash)
    mmode <- liftEffect TransportStore.load
    for_ mmode \m -> H.modify_ _ { mode = m }
    liftEffect $ TransportStore.onChange (HS.notify listener ModeStored)
    handleAction RoutingStored
    liftEffect $ RStore.onChange (HS.notify listener RoutingStored)
    free <- liftEffect $ fromMaybe 120.0 <$> Tempo.load
    rig <- liftEffect $ Binnacle.connect { url: Web.rigUrl rigUrl, tempo: free }
    t0 <- liftEffect dateNow
    H.modify_ _ { rig = Just rig, freeTempo = free, tempo = free, freeT0 = t0 * 1000.0 }
    liftEffect $ Tempo.onChange (HS.notify listener TempoStored)
    liftEffect $ Mix.onChange (HS.notify listener MixStored)
    -- the chart's Geode band: the synths and the mix, kept as other pages
    -- change them
    handleAction MixStored
    handleAction SynthsStored
    liftEffect $ Synth.onChange (HS.notify listener SynthsStored)
    void $ liftEffect $ Mix.onMeters (HS.notify listener <<< MeterIn)
    win <- liftEffect window
    void $ H.subscribe $ eventListener KET.keydown (Window.toEventTarget win) (map KeyDown <<< KE.fromEvent)
    -- the stage's text objects: the harmony routes, and Vetula's cards for
    -- its voices; asked for again whenever the socket (re)opens
    -- Limulus's engine, as last chosen here or in Limulus
    eng <- liftEffect LimulusEngine.load
    H.modify_ _ { limulusEngine = eng }
    liftEffect $ LimulusEngine.onChange (HS.notify listener <<< LimulusEngineChanged)
    -- a plain click on a ghost fish stays here; cmd-click opens it behind
    liftEffect BackgroundOpen.install
    liftEffect $ Binnacle.onAppMessage rig (HS.notify listener <<< RigFrame)
    liftEffect $ Binnacle.onOpen rig (HS.notify listener RigOpen)
    bus <- liftEffect Bus.open
    H.modify_ _ { bus = Just bus }
    liftEffect $ Bus.onMessage bus (HS.notify listener <<< FromBus)
    -- Ask every open page to say what it is now, rather than on its next tick.
    liftEffect $ Bus.post bus Bus.Hello
    liftEffect $ Midi.requestAccess case _ of
      Just access -> do
        HS.notify listener (GotMidi access)
        Midi.outputNames access >>= HS.notify listener <<< SetPorts
      Nothing -> HS.notify listener (SetPorts [])
    void $ H.fork do
      sets <- liftAff SampleSets.load
      H.modify_ _ { sampleSets = sets }
    _ <- liftEffect $ setInterval 1000 (HS.notify listener Tick)
    _ <- liftEffect $ setInterval 40 (HS.notify listener ClockTick)
    handleAction Tick
    _ <- liftEffect $ setInterval 3000 (HS.notify listener BosunPoll)
    handleAction BosunPoll
    _ <- liftEffect $ setInterval 10000 (HS.notify listener DoctorPoll)
    handleAction DoctorPoll

  -- Once a second: the clock, the rig link, and which tabs have gone quiet.
  -- State is written only when something shown changes.
  Tick -> do
    st <- H.get
    now <- liftEffect dateNow
    up <- case st.rig of
      Nothing -> pure false
      Just bin -> liftEffect $ Transport.isConnected (Binnacle.socket bin)
    reading <- traverse (\bin -> liftEffect (Clock.read (Binnacle.clock bin))) st.rig
    let
      -- Link's tempo once anchored; until then the free run the pages keep
      tempo = maybe st.freeTempo (\r -> if r.locked then r.tempo else st.freeTempo) reading
      locked = maybe false _.locked reading
      openBefore = map _.slot (filter (isOpen st) machines)
      openAfter = map _.slot (filter (isOpen st { now = now }) machines)
    when (up /= st.rigUp || tempo /= st.tempo || locked /= st.locked || openBefore /= openAfter || st.now == 0.0)
      (H.modify_ _ { now = now, rigUp = up, tempo = tempo, locked = locked })
    -- the rig's marks are the rig's: gone with it, sent again when it returns
    when (st.rigUp && not up) (H.modify_ _ { rigLoops = Map.empty })

  -- The tempo widget's beats, from this page's clock.
  ClockTick -> do
    st <- H.get
    for_ st.rig \bin -> do
      r <- liftEffect $ Clock.read (Binnacle.clock bin)
      let reading = TempoWidget.reading st.freeTempo r
      when (Just reading /= st.clock) (H.modify_ _ { clock = Just reading })
      when (r.anchorsRefused /= st.pageRefused) (H.modify_ _ { pageRefused = r.anchorsRefused })
  -- The tempo, typed here: for every page and, with the rig up, for Link.
  SetTempo v -> for_ (Number.fromString v) setTempo
  BumpTempo d -> do
    st <- H.get
    setTempo (st.tempo + d)
  TempoStored -> do
    mfree <- liftEffect Tempo.load
    for_ mfree \free -> H.modify_ \s -> s { freeTempo = free, tempo = if s.locked then s.tempo else free }
  KeyDown ke | KE.key ke == "Escape" -> H.modify_ _ { armed = Nothing, peeked = Nothing, fxOpen = false }
  -- E: the effects' settings, over the chart (not while typing in a field,
  -- and not with a modifier, which the tempo keys use)
  KeyDown ke | (KE.key ke == "e" || KE.key ke == "E") && not (KE.altKey ke || KE.ctrlKey ke || KE.metaKey ke) -> do
    typing <- liftEffect (isFormField (KE.toEvent ke))
    st <- H.get
    unless (typing || st.mixerOpen || st.matrix) do
      liftEffect $ preventDefault (KE.toEvent ke)
      handleAction (OpenFx (not st.fxOpen))
  KeyDown ke -> for_ (Tempo.hotkey ke) \d -> do
    liftEffect $ preventDefault (KE.toEvent ke)
    handleAction (BumpTempo d)

  FromBus msg -> case msg of
    Bus.State s -> do
      now <- liftEffect dateNow
      st <- H.get
      let changed = map _.state (Map.lookup s.machine st.heard) /= Just s || wasClosed st s.machine
      -- Keep the time heard without re-rendering on every heartbeat.
      if changed
        then H.modify_ \x -> x { heard = Map.insert s.machine { state: s, at: now } x.heard, now = now }
        else H.modify_ \x -> x { heard = Map.insert s.machine { state: s, at: now } x.heard }
    Bus.Bye slot -> H.modify_ \x -> x { heard = Map.delete slot x.heard }
    _ -> pure unit

  ModeStored -> do
    mmode <- liftEffect TransportStore.load
    for_ mmode \m -> H.modify_ _ { mode = m }

  -- The dashboard's switch is the mode for every page: saved, and every page
  -- follows through its storage listener.
  -- Atlantis asks for the rig: a held group is raised. Solo leaves the rig
  -- as it is; lowering it is the Atlantis page's, and deliberate.
  SetMode m -> do
    H.modify_ _ { mode = m }
    liftEffect $ TransportStore.save m
    st <- H.get
    when (m == Atlantis && maybe false (\h -> h.desired /= "up") st.bosun)
      (handleAction (RigGroup "up"))

  -- A machine's fish. With its page open, the page is told. With none, a
  -- stop goes to the rig itself, as Limulus would send it; a start needs
  -- the page, which holds what to play.
  -- Selene has no Play: what it applied runs on the modular, page or no
  -- page, so its fish hushes the rig's banks or gives them back.
  Command "selene" play -> do
    sendRig (if play then "selene-resume" else RigLoops.cueLine "selene" "hush")
    sendRig "selene-applied"

  Command slot play -> do
    st <- H.get
    let open = maybe false (isOpen st) (find (\m -> m.slot == slot) machines)
    if open then post (if play then Bus.Play slot else Bus.Stop slot)
    -- the rig has no voice for Melichthys: nothing of it to hush there
    else when (not play && slot /= "melichthys") (sendRig (RigLoops.cueLine slot "hush"))

  -- A loop's starfish: the line Limulus would send, to the rig.
  LoopToggle m k sounding ->
    sendRig (RigLoops.cueLine m (if sounding then "loop " <> show k <> " hush" else "loop " <> show k))

  StopAll -> do
    st <- H.get
    for_ machines \m -> when (playing st m) (post (Bus.Stop m.slot))
    unless (null (liveBanks st)) (handleAction (Command "selene" false))

  -- Kill every voice on the rig, orphans included, and stop every page's
  -- transport. The same Hush as each page's, for all of them at once.
  Hush -> do
    st <- H.get
    for_ st.rig \bin -> liftEffect $ Transport.send (Binnacle.socket bin) "hush"
    post Bus.Hush

  RoutingStored -> do
    mtbl <- liftEffect RStore.load
    for_ mtbl \t -> H.modify_ _ { table = t }
    syncCards

  -- At first run, with nothing stored, the default table is made for the ports
  -- this machine has and saved, as every other page with a router does.
  SetPorts ns -> do
    before <- H.get
    H.modify_ _ { ports = ns, portsRead = true }
    -- the FH-2 back on USB: its daemon gave up while it was away, and the
    -- drum-gate breakout must be applied again after a power cycle
    when (before.portsRead && not (hasFh2 before.ports) && hasFh2 ns) do
      handleAction (Heal "fh2" "fh2-daemon")
      -- the drum kit starts by itself once the daemon is up, if it waits on
      -- it (Bosun d4e101d); relaunched only if it gave up or was parked
      let drumkit = find (\sv -> sv.id == "fh2-drumkit") (maybe [] _.services before.bosun)
      when (maybe true (\sv -> isNothing sv.waitingOn) drumkit) (handleAction (RigRestart "fh2-drumkit"))
    stored <- liftEffect RStore.load
    when (isNothing stored) do
      let t = RM.defaultTableFor ns
      liftEffect $ RStore.save t
      H.modify_ _ { table = t }
    -- a saved IAC bus this browser no longer has: moved to the one it has
    healed <- liftEffect (RStore.heal ns)
    for_ healed \t -> H.modify_ _ { table = t }
    syncCards

  FromHash h -> do
    -- the web has no rig: the X-ray, Storage and the routing grids are its
    H.modify_ _ { lens = if Web.onTheWeb then FlowView.Flowing else lensOfHash h, confirmingDown = false }
    if isRoutingHash h && not Web.onTheWeb then H.modify_ _ { mixerOpen = false } *> handleAction (OpenMatrix Nothing)
    else if h == "geode" then handleAction OpenMixer
    else H.modify_ _ { matrix = false, focus = Nothing, pick = Nothing, mixerOpen = false }

  Hover m -> H.modify_ _ { hot = m }

  ShowRelays b -> H.modify_ _ { relays = b }

  -- Every three seconds: which of the group's daemons are up.
  BosunPoll -> void $ H.fork do
    h <- liftAff Bosun.state
    now <- liftEffect dateNow
    st <- H.get
    when (h /= st.bosun) (H.modify_ _ { bosun = h })
    -- a restart's outcome is judged against the clock
    unless (null st.asked) (H.modify_ _ { now = now })
    -- and what the modular is running, which a Selene edit or a hush moves
    sendRig "selene-applied"

  -- Every ten seconds: the rig's checks, for what Bosun cannot see (is
  -- es9-daemon's stream reaching the ES-9; does a daemon's socket answer),
  -- and the MIDI ports again, for the FH-2. Nothing is restarted when the
  -- ES-9 returns: es9-daemon reopens it by itself.
  DoctorPoll -> void $ H.fork do
    d <- liftAff RigChecks.checks
    st <- H.get
    when (d /= st.doctor) (H.modify_ _ { doctor = d })
    for_ st.midi \access -> do
      ns <- liftEffect (Midi.outputNames access)
      when (ns /= st.ports) (handleAction (SetPorts ns))

  GotMidi access -> H.modify_ _ { midi = Just access }

  SetLimulusEngine e -> do
    H.modify_ _ { limulusEngine = e }
    liftEffect (LimulusEngine.save e)

  LimulusEngineChanged e -> H.modify_ _ { limulusEngine = e }

  -- A module back: restart the daemon that drives it (through the Atlantis
  -- page's restart, so it shows there), then ask the rig to give it back
  -- what Selene had applied. A power cycle of the rack heals itself.
  Heal socket service -> do
    handleAction (RigRestart service)
    void $ H.fork do
      liftAff (delay (Milliseconds 6000.0))
      sendRig ("selene-reapply " <> socket)

  RigRestart id -> handleAction (RigControl "restart" id)

  -- Restart, relaunch or park one daemon. What happened is read from
  -- /state, not the reply.
  RigControl verb id -> do
    now <- liftEffect dateNow
    st <- H.get
    let before = find (\sv -> sv.id == id) (maybe [] _.services st.bosun)
    H.modify_ _ { now = now, asked = [ { service: id, at: now, before } ] <> filter (\a -> a.service /= id) st.asked }
    void $ H.fork do
      _ <- liftAff (Bosun.control verb id)
      handleAction BosunPoll

  RigGroup verb -> do
    H.modify_ _ { confirmingDown = false }
    void $ H.fork do
      _ <- liftAff (Bosun.control verb "")
      handleAction BosunPoll

  ConfirmDown b -> H.modify_ _ { confirmingDown = b }

  -- The X-ray keeps the Atlantis page's old address (a lamp's link, a
  -- bookmark). writeHash is replaceState, which fires no hashchange, so the
  -- state is set here as well.
  SetLens l -> do
    H.modify_ _ { lens = l, confirmingDown = false }
    liftEffect (Route.writeHash (hashOfLens l))

  KeyToggle k -> H.modify_ \x -> x { hidden = if k `elem` x.hidden then filter (_ /= k) x.hidden else x.hidden <> [ k ] }
  KeyHover k -> H.modify_ _ { keyHot = k }
  KeyAll -> H.modify_ _ { hidden = [] }

  -- A port, then its other end: a source and an input make a cable (or
  -- unplug the one they already make). The rig owns the table: this sends
  -- the change, as the matrix does, and draws what the stage says back.
  PortClick id | not patchEditable -> handleAction (Peek (routeOwner id))
  PortClick id -> do
    st <- H.get
    case st.armed of
      Nothing -> H.modify_ _ { armed = Just id }
      Just a
        | a == id -> H.modify_ _ { armed = Nothing }
        | Just pair <- patchPair a id -> do
            H.modify_ _ { armed = Nothing }
            for_ (Router.toggle pair.line pair.input st.router) sendRig
        | otherwise -> H.modify_ _ { armed = Just id }

  Peek slot -> H.modify_ \x -> x { peeked = if x.peeked == Just slot then Nothing else Just slot }

  CableClick source _ | not patchEditable -> handleAction (Peek (routeOwner source))
  CableClick source input -> do
    st <- H.get
    H.modify_ _ { armed = Nothing }
    for_ (patchPair source ("in:" <> input)) \pair ->
      for_ (Router.toggle pair.line pair.input st.router) sendRig

  ShowAllVoices b -> H.modify_ _ { allVoices = b }


  RigOpen -> do
    H.modify_ _ { vetulaSent = Nothing }
    -- the stage's texts: the router's routes and Vetula's cards, both
    sendRig Router.subscribeLine
    sendRig RigLoops.syncLine
    sendRig "stage-subscribe"
    sendRig "selene-applied"

  RigFrame msg -> do
    for_ (LinkHealth.read msg) \l -> do
      old <- H.gets _.link
      when (Just l /= old) (H.modify_ _ { link = Just l })
    for_ (readApplied msg) \bs -> do
      old <- H.gets _.seleneBanks
      when (bs /= old) (H.modify_ _ { seleneBanks = bs })
    for_ (readStage msg) \e -> H.modify_ \x -> x { rigPlaying = Map.insert e.slot e.playing x.rigPlaying }
    for_ (StageCards.readFrame msg) case _ of
      StageCards.Table t -> H.modify_ _ { stageCards = Just t }
      StageCards.Written n t -> H.modify_ \x -> x { stageCards = Map.alter (const t) n <$> x.stageCards }
    for_ loopMachines \m -> do
      for_ (RigLoops.readLoops m msg) \marks -> H.modify_ \x -> x { rigLoops = Map.insert m marks x.rigLoops }
      when (RigLoops.readClear m msg) (H.modify_ \x -> x { rigLoops = Map.delete m x.rigLoops })
    st <- H.get
    for_ (Router.readFrame msg st.router) \r -> do
      H.modify_ _ { router = r }
      syncCards

  NoOp -> pure unit

  OpenMatrix focus -> do
    -- the view is its address, however it was opened (a tab, the chart)
    liftEffect (Route.writeHash "routing")
    folds <- liftEffect RoutingFolds.load
    synths <- liftEffect Instruments.load
    H.modify_ _ { matrix = true, routingFolds = folds, mixerOpen = false, focus = focus, pick = Nothing, sheet = Nothing, synths = synths }
    -- the firmwares' params, once: geode-web's table, from /geode/
    st <- H.get
    when (Object.isEmpty st.geodePanels) do
      panels <- liftAff (attempt GeodePanels.load)
      for_ panels \ps -> H.modify_ _ { geodePanels = ps }

  EditSynth e -> do
    st <- H.get
    let synths = Rack.applyEdit e st.synths
    liftEffect do
      Synth.save synths
      Geode.refresh
    H.modify_ _ { synths = synths }
    case e of
      -- a new synth opens on its own sheet
      Rack.AddSynth f -> H.modify_ _ { sheet = Just ("geode:" <> Rack.newName f st.synths) }
      Rack.RemoveSynth _ -> H.modify_ _ { sheet = Nothing }
      _ -> pure unit

  OpenMixer -> do
    liftEffect (Route.writeHash "geode")
    mix <- liftEffect Mix.load
    synths <- liftEffect Instruments.load
    H.modify_ _ { mixerOpen = true, mix = mix, synths = synths, matrix = false, meters = [] }
    -- the effects' params, once: geode-web's table, from /geode/
    st <- H.get
    when (Object.isEmpty st.geodePanels) do
      panels <- liftAff (attempt GeodePanels.load)
      for_ panels \ps -> H.modify_ _ { geodePanels = ps }
  OpenFx b -> do
    H.modify_ _ { fxOpen = b }
    st <- H.get
    when (b && Object.isEmpty st.geodePanels) do
      panels <- liftAff (attempt GeodePanels.load)
      for_ panels \ps -> H.modify_ _ { geodePanels = ps }

  -- The Geode band on the chart: a line toggles what it carries, a box mutes
  -- its synth, an effect's box opens the effects' settings, the mix's the
  -- Mixer.
  Band click -> do
    st <- H.get
    case click of
      FlowView.BandBox "g:mix" -> handleAction OpenMixer
      FlowView.BandBox "g:delay" -> handleAction (OpenFx true)
      FlowView.BandBox "g:reverb" -> handleAction (OpenFx true)
      FlowView.BandBox id -> for_ (stripPrefix (Pattern "g:") id) \name -> handleAction (EditMix (Mix.ToggleMute name))
      FlowView.BandLine "g:delay" "g:reverb" ->
        toggleLevel "delay/reverb" st.mix.delayToReverb (handleAction <<< EditMix <<< Mix.SetDelayToReverb)
      FlowView.BandLine "g:delay" "g:mix" -> handleAction (EditMix (Mix.ToggleReturnMute Mix.Delay))
      FlowView.BandLine "g:reverb" "g:mix" -> handleAction (EditMix (Mix.ToggleReturnMute Mix.Reverb))
      FlowView.BandLine from to -> for_ (stripPrefix (Pattern "g:") from) \name -> case to of
        "g:mix" -> handleAction (EditMix (Mix.ToggleMute name))
        "g:delay" -> send name Mix.Delay
        "g:reverb" -> send name Mix.Reverb
        _ -> pure unit
    where
    send name b = do
      st <- H.get
      let s = Mix.strip name st.mix
      toggleLevel (name <> "/" <> Mix.sendKey b) (if b == Mix.Delay then s.sends.delay else s.sends.reverb)
        (handleAction <<< EditMix <<< Mix.SetSend name b)
    -- off keeps the level it had; on brings it back, or −12 dB the first time
    toggleLevel key db set = do
      st <- H.get
      if db > Mix.minDb then do
        H.modify_ _ { sendLevels = Map.insert key db st.sendLevels }
        set Mix.minDb
      else set (fromMaybe (-12.0) (Map.lookup key st.sendLevels))

  CloseMixer -> do
    H.modify_ _ { mixerOpen = false }
    liftEffect (Route.writeHash "")
  -- saved, and every page sounding Geode follows through its storage listener
  EditMix e -> do
    st <- H.get
    let mix = Mix.applyEdit e st.mix
    liftEffect (Mix.save mix)
    H.modify_ _ { mix = mix }
  MixStored -> do
    mix <- liftEffect Mix.load
    H.modify_ _ { mix = mix }
  SynthsStored -> do
    synths <- liftEffect Instruments.load
    H.modify_ _ { synths = synths }
  -- kept only while the mixer is open: a frame a tenth of a second would
  -- otherwise redraw the chart for nothing
  MeterIn f -> do
    st <- H.get
    when st.mixerOpen do
      at <- liftEffect dateNow
      H.modify_ _ { now = at, meters = Array.snoc (Array.filter (\h -> h.frame.page /= f.page) st.meters) { frame: f, at } }

  CloseMatrix -> do
    H.modify_ _ { matrix = false, focus = Nothing, pick = Nothing, sheet = Nothing }
    liftEffect (Route.writeHash "")

  PickCell p -> H.modify_ _ { pick = p, sheet = Nothing }

  OpenSheet k -> H.modify_ _ { sheet = k, pick = Nothing }
  FoldDrums b -> H.modify_ _ { foldDrums = b, pick = Nothing }
  -- writeHash is replaceState, which fires no hashchange
  FoldRouting changes -> do
    st <- H.get
    let folds = foldl (\o c -> Object.insert c.key c.folded o) st.routingFolds changes
    liftEffect (RoutingFolds.save folds)
    H.modify_ _ { routingFolds = folds, pick = Nothing }

  -- A sample voice's ▶: played once, now, through the rig.
  Audition dest -> for_ (RO.auditionLine dest) sendRig

  -- Several edits as one change: an added leg, then its port and value. Saved,
  -- and every page with a machine that reads the table picks it up through its
  -- storage listener.
  Edits es -> do
    st <- H.get
    let
      ctx = { ports: st.ports, sampleSets: st.sampleSets }
      step t e = fromMaybe t (RE.apply ctx e t)
      t' = foldl step st.table es
    liftEffect $ RStore.save t'
    H.modify_ _ { table = t' }
    syncCards

  -- A link in the chart opens the routing grid, its column lit, and its
  -- machine and the column's group unfolded so the light can be seen.
  ChartLink m to -> when (m `elem` [ "odonus", "balistes", "selene", "limulus" ]) do
    let
      drums = m == "balistes" || m == "limulus"
      focus
        | Just p <- stripPrefix (Pattern "port:") to = Just ("midi:" <> p)
        | to == "fh2" = Just (if drums then "fh2gate" else "fh2env")
        | to == "d-dirt" = Just "sample"
        | otherwise = Nothing
    handleAction (OpenMatrix focus)
    handleAction (FoldRouting (Matrix.revealing m focus <#> \key -> { key, folded: false }))

  where
  sendRig line = do
    mrig <- H.gets _.rig
    for_ mrig \bin -> liftEffect $ Transport.send (Binnacle.socket bin) line
  post msg = do
    mbus <- H.gets _.bus
    for_ mbus \bus -> liftEffect $ Bus.post bus msg

-- | Whether a message is from a machine the dashboard lists and has not heard
-- | from lately.
wasClosed :: State -> String -> Boolean
wasClosed st slot = maybe true (not <<< isOpen st) (find (\m -> m.slot == slot) machines)

-- | The routing table as the chart draws it. Vetula's rows are its voices
-- | only while they sound (AC, 2026-10-29: the table, drawn whole, showed
-- | voices that did not exist): a channel row while a card on the stage
-- | plays on it unmuted, and the default row (the page's own previews and
-- | playing) only in Solo, where the page plays itself. Until the rig has
-- | said what is on its stage, the table as it is.
chartTable :: State -> RM.Table
chartTable st = case st.stageCards of
  Nothing -> st.table
  Just cards ->
    let sounding = StageCards.soundingChannels cards
    in Array.filter (\r -> case r.source of
         RM.SVetulaVoice "" -> st.mode == Solo
         RM.SVetulaVoice _ -> maybe false (\ch -> Array.elem ch sounding) (RM.cardChannelOf r.source)
         _ -> true) st.table

isOpen :: State -> Machine -> Boolean
isOpen st m = case Map.lookup m.slot st.heard of
  Just h -> st.now - h.at < openWindowMs
  Nothing -> false

playing :: State -> Machine -> Boolean
playing st m = isOpen st m && maybe false _.state.playing (Map.lookup m.slot st.heard)

-- ---------------------------------------------------------------------------
-- View
-- ---------------------------------------------------------------------------

render :: forall m. State -> H.ComponentHTML Action () m
render st =
  HH.div [ cls "dash" ]
    [ topBar st
    , HH.main [ cls "body" ]
        [ case unit of
            _
              | st.matrix -> routing
              | st.mixerOpen -> Mixer.view { mix: st.mix
                  -- on the web, only the synths of the machines it serves
                  , synths: if Web.onTheWeb then filter (\g -> g.name /= "balistes") st.synths else st.synths
                  , heard: st.meters, now: st.now, panels: st.geodePanels, onEdit: EditMix, onClose: CloseMixer }
              | otherwise -> flowChart st
        ]
    ]
  where
  routing = Matrix.view
          { table: st.table, ports: st.ports, cards: VetulaSync.cardChannels st.router, sampleSets: st.sampleSets
          , pick: st.pick, focus: st.focus, sheet: st.sheet, fold: st.foldDrums, folds: st.routingFolds, onFolds: FoldRouting
          , onEdits: Edits, onPick: PickCell, onSheet: OpenSheet, onAudition: Audition
          , onFold: FoldDrums, onClose: CloseMatrix
          , synths: st.synths, geodePanels: st.geodePanels, onSynth: EditSynth }

-- | The signal-flow chart: what the open pages drive, by the path the mode
-- | gives them. Conspicillum and Quadrat route themselves rather than through
-- | the table, so their routes are stated here.
-- | A `stage {"slot", "playing", …}` line: what the rig plays for a slot.
readStage :: String -> Maybe { slot :: String, playing :: Boolean }
readStage line = String.stripPrefix (Pattern "stage ") line >>= \json -> hush (readJSON json)

-- | Beside the tempo, while Link is driving it: the peers, and the refused
-- | anchors only when there are any (or a receiver did not answer); every
-- | count, by receiver, on hover.
linkHealth :: forall w i. State -> HH.HTML w i
linkHealth st = case st.link of
  Just l | st.locked ->
    let
      counts = l.refused <> [ { receiver: "this page", count: Just st.pageRefused } ]
      refused = Array.foldl (+) 0 (Array.mapMaybe _.count counts)
      silent = Array.filter (isNothing <<< _.count) counts
      peers = case l.peers of
        0 -> "no peers"
        1 -> "1 peer"
        n -> show n <> " peers"
      problem
        | refused > 0 = [ HH.span [ cls "link-refused" ] [ HH.text (show refused <> " refused") ] ]
        | not (null silent) = [ HH.span [ cls "link-silent" ] [ HH.text "?" ] ]
        | otherwise = []
      tip = "Link: " <> peers <> " besides the rig.\nAnchors refused, which should all be 0:\n"
        <> String.joinWith "\n" (counts <#> \c -> "  " <> c.receiver <> ": " <> maybe "no answer" show c.count)
    in
      HH.span [ cls "link-health", HP.title tip ] ([ HH.text peers ] <> problem)
  _ -> HH.text ""

-- | A bank the rig keeps for the modular, and whether a hush has silenced it
-- | (es9-daemon's panic for the ES-9; for the FH-2, the keeper's depth-0
-- | copy, until its daemon has a `silence`).
type SeleneBank = { socket :: String, bank :: String, family :: String, slots :: Int, hushed :: Boolean }

-- | A `selene-applied [...]` line.
readApplied :: String -> Maybe (Array SeleneBank)
readApplied line = String.stripPrefix (Pattern "selene-applied ") line >>= hush <<< readJSON

-- | The banks the modular is running now: the chart's.
liveBanks :: State -> Array Flow.Polysignal
liveBanks st = st.seleneBanks # Array.mapMaybe \b ->
  if b.hushed then Nothing else Just { socket: b.socket, bank: b.bank, family: b.family, slots: b.slots }

-- | Whether the FH-2 is among the MIDI ports.
hasFh2 :: Array String -> Boolean
hasFh2 = Array.any (String.contains (Pattern "FH-2"))

-- | An input's word on the chart.
inputWord :: HarmonyRoute.Input -> String
inputWord = case _ of
  HarmonyRoute.OdonusGrid -> "grid"
  HarmonyRoute.OdonusOut -> "out"

-- | Two ports clicked, as a matrix cell: one a source (`src:…`), the other
-- | an input (`in:…`), in either order.
-- | The patch bay draws the harmony routes but does not change them (AC,
-- | 2026-10-05: docs/kb/plans/harmony-routes-coherent.md). Vetula says what its
-- | voices feed, Odonus chooses its own scale, Limulus writes `route $` lines;
-- | the chart shows the result. A click on a port or a cable shows the machine
-- | that owns it instead. Patching here as a live move may come back.
patchEditable :: Boolean
patchEditable = false

-- | The machine to go to for a port: Vetula for its key and voices, Limulus
-- | for a typed scale or harmony, Odonus for its inputs.
routeOwner :: String -> String
routeOwner id
  | id == "src:key" || isJust (String.stripPrefix (String.Pattern "src:v") id) = "vetula"
  | isJust (String.stripPrefix (String.Pattern "src:") id) = "limulus"
  | otherwise = "odonus"

patchPair :: String -> String -> Maybe { line :: Router.Line, input :: HarmonyRoute.Input }
patchPair a b = case lineOf a, inputOf b, lineOf b, inputOf a of
  Just line, Just input, _, _ -> Just { line, input }
  _, _, Just line, Just input -> Just { line, input }
  _, _, _, _ -> Nothing
  where
  lineOf id = case String.stripPrefix (Pattern "src:") id of
    Just "key" -> Just Router.RKey
    Just "scale" -> Just Router.RScale
    Just "harmony" -> Just Router.RHarmony
    Just v -> String.stripPrefix (Pattern "v") v >>= Int.fromString <#> Router.RVoice
    Nothing -> Nothing
  inputOf = case _ of
    "in:grid" -> Just HarmonyRoute.OdonusGrid
    "in:out" -> Just HarmonyRoute.OdonusOut
    _ -> Nothing

-- | The machines whose marks the rig keeps.
loopMachines :: Array String
loopMachines = [ "odonus", "vetula" ]

-- | The Geode band's inputs: this browser's synths, with their sends as
-- | the stored mix has them.
geodeBand :: State -> Flow.GeodeMix
geodeBand st =
  { synths: st.synths <#> \g ->
      { name: g.name, firmware: firmwareLabel g.firmware, mute: (Mix.strip g.name st.mix).mute
      , reverb: Mix.sendGain st.mix g.name Mix.Reverb, delay: Mix.sendGain st.mix g.name Mix.Delay }
  , delayToReverb: Mix.delayToReverbGain st.mix
  , delayReturn: Mix.returnGain st.mix Mix.Delay
  , reverbReturn: Mix.returnGain st.mix Mix.Reverb
  }

flowChart :: forall m. State -> H.ComponentHTML Action () m
flowChart st =
  HH.section [ cls "flow", HP.attr (AttrName "aria-label") "Where it all goes" ]
    ( (case st.lens of
          FlowView.XRay -> [ xrayStrip st ]
          FlowView.Storage -> [ storageStrip ]
          FlowView.Flowing -> []) <>
    [ HH.div [ cls ("flow-chart" <> if st.allVoices then " all-voices" else "") ]
        [ FlowView.chart { hover: Hover, link: ChartLink, port: PortClick, cable: CableClick, play: Command, peek: Peek, restart: RigControl, engine: SetLimulusEngine, loop: LoopToggle, band: Band } st.hot { playing: Array.nub (map _.slot (filter (playing st) machines) <> (if null (liveBanks st) then [] else [ "selene" ])), rigUp: st.rigUp, tempo: st.tempo, lamps, hidden: st.hidden, keyHot: st.keyHot, patch, dock, locked: st.locked, peeked: st.peeked, lens: st.lens, limulusEngine: st.limulusEngine }
            ( Flow.flow
                { mode: st.mode
                , table: chartTable st
                , ports: { found: st.ports, rigUp: st.rigUp }
                , machines: map _.slot (filter (isOpen st) machines)
                -- Vetula is always drawn as its voices, P to W, each a ribbon
                -- to follow (AC, 2026-10-29: "represent Vetula voices as eight
                -- different ribbons"); Every voice opens the rest
                , open: if st.allVoices then map _.slot machines else [ "vetula" ]
                , extras
                , relays: st.relays
                , loops: rigLoops
                , rigUp: st.rigUp
                , down: downNodes
                , quantise
                , rigOnly: filter rigOnly (map _.slot machines)
                , polysignals: liveBanks st
                , geode: geodeBand st
                }
            )
        ]
    ] <> fxPanel <>
    [ HH.div [ cls "flow-foot" ]
        [ FlowView.key { toggle: KeyToggle, hover: KeyHover, all: KeyAll } { hidden: st.hidden, keyHot: st.keyHot }
        ]
    ])
  where
  -- The effects' settings over the chart: Magnetite's and Celestine's, as
  -- the Mixer has them (a click on an effect's box, or E; Esc closes).
  fxPanel
    | st.fxOpen =
        [ HH.aside [ cls "fx-panel", HP.attr (AttrName "aria-label") "The Geode effects' settings" ]
            [ HH.div [ cls "fx-head" ]
                [ HH.span_ [ HH.text "Effects" ]
                , HH.span [ cls "fx-keys" ] [ HH.text "E or Esc to close" ]
                , HH.button [ cls "btn small", HE.onClick \_ -> OpenFx false, HP.title "Close (E or Esc)" ] [ HH.text "×" ]
                ]
            , Mixer.effects { mix: st.mix, panels: st.geodePanels, onEdit: EditMix }
            ]
        ]
    | otherwise = []
  -- Every machine, for the chart's dock and its fish.
  dock = machines <#> \m ->
    let heard = Map.lookup m.slot st.heard
    in
      { slot: m.slot, name: m.name, open: isOpen st m
      , playing: playing st m || remote m.slot && not (null (liveBanks st))
      , playable: m.playable
      , alias: if isOpen st m then heard >>= _.state.alias else Nothing
      , href: m.href, target: m.target
      , rig: rigOnly m.slot
      , remote: remote m.slot
      }
  -- Selene, once the rig keeps banks for it: played and stopped on the rig
  remote slot = slot == "selene" && not (null st.seleneBanks)
  -- machines with a `$ hush` on the rig (Selene's silences its banks)
  rigOnly slot = slot `elem` [ "odonus", "vetula", "balistes", "conspicillum", "selene" ]
    && st.rigUp
    -- the stage says so; or, for Selene, the rig keeps banks the modular runs
    && (Map.lookup slot st.rigPlaying == Just true || slot == "selene" && not (null (liveBanks st)))
    && not (maybe false (isOpen st) (find (\m -> m.slot == slot) machines))
  -- The patch bay: a port for every row of the harmony matrix, the cables
  -- its routes make, and the port clicked first.
  -- On the web the patch bay is the rig's (`odonus/feeds`): Odonus follows
  -- Vetula from its own Key strip there, so the chart has nothing to patch.
  patch =
    { sources: if Web.onTheWeb then [] else Router.rows st.router <#> \row ->
        let
          allowed = map inputWord (filter (Router.allowed row) [ HarmonyRoute.OdonusGrid, HarmonyRoute.OdonusOut ])
        in case row of
          Router.RKey -> { id: "src:key", short: "K", label: "key" <> maybe "" (\k -> " " <> k) st.router.vetulaKey, machine: Just "vetula", allowed }
          Router.RVoice v -> { id: "src:v" <> show v, short: voiceLetter v, label: "voice " <> voiceLetter v, machine: Just "vetula", allowed }
          Router.RScale -> { id: "src:scale", short: "S", label: "scale " <> st.router.scalePattern, machine: Nothing, allowed }
          Router.RHarmony -> { id: "src:harmony", short: "H", label: "harmony " <> st.router.harmony, machine: Nothing, allowed }
    , routes: st.router.routes <#> \rt ->
        { input: inputWord rt.input
        , held: Array.elem rt.input st.router.locks
        , source: case rt.source of
            HarmonyRoute.VetulaKey -> "src:key"
            HarmonyRoute.VetulaVoice v -> "src:v" <> show v
            HarmonyRoute.Scale _ -> "src:scale"
            HarmonyRoute.Harmony _ -> "src:harmony"
        }
    , armed: st.armed
    }
  -- The harmony routes as quantisation: what feeds Odonus's grid and out.
  quantise = st.router.routes <#> \rt ->
    { target: "odonus"
    , input: case rt.input of
        HarmonyRoute.OdonusGrid -> "grid"
        HarmonyRoute.OdonusOut -> "out"
    , machine: case rt.source of
        HarmonyRoute.VetulaKey -> Just "vetula"
        HarmonyRoute.VetulaVoice _ -> Just "vetula"
        _ -> Nothing
    , label: case rt.source of
        HarmonyRoute.VetulaKey -> "key" <> maybe "" (\k -> " " <> k) st.router.vetulaKey
        HarmonyRoute.VetulaVoice v -> "voice " <> voiceLetter v
        HarmonyRoute.Scale sc -> "scale " <> sc.pattern
        HarmonyRoute.Harmony h -> "harmony " <> h
    -- a voice's chords: the line starts at that voice when Vetula is open
    , source: case rt.source of
        HarmonyRoute.VetulaVoice v -> Just (RM.cardSource v)
        _ -> Nothing
    }
  services = maybe [] _.services st.bosun
  lamps = deviceLamps st <> serviceLamps st
  downNodes = Array.nub $ (services # Array.mapMaybe \sv ->
    if Bosun.lampOf sv == Bosun.Down && Bosun.breaksStreams sv.id then Bosun.nodeOf sv.id else Nothing)
      -- what the doctor sees: the ES-9 off the bus, es9-daemon's socket dead
      <> (if maybe false RigChecks.es9Absent st.doctor then [ "es9" ] else [])
      <> (if maybe false (elem "es9-daemon" <<< RigChecks.refusing) st.doctor then [ "d-es9" ] else [])
  rigLoops = do
    Tuple m marks <- Map.toUnfoldable st.rigLoops
    mk <- Array.reverse marks
    pure { machine: m, n: mk.n, playing: mk.playing }
  extras =
    [ { machine: "conspicillum", dest: RM.DSample { set: "", n: 0, begin: 0, end: 100, reverse: false, gain: 100, chop: 1 }, via: Nothing }
    , { machine: "quadrat", dest: RM.DEs9Cv { jack: 1, gate: 0 }, via: Just "foi" }
    -- Limulus: its Tidal streams to SuperDirt, and `drums $` down the drum
    -- lanes' own routing.
    -- its Tidal: through the rig, or (sent to Haskell Tidal) through GHCi
    , { machine: "limulus", dest: RM.DSample { set: "d1–d16", n: 0, begin: 0, end: 100, reverse: false, gain: 100, chop: 1 }, via: if st.limulusEngine == "ghci" then Just "ghci" else Nothing }
    -- Melichthys: its heads down Odonus's heads' routes, and its ground's
    -- chords on its own strings
    , { machine: "melichthys", dest: RM.DGeode { synth: "melichthys" }, via: Nothing }
    ] <> map (\dest -> { machine: "limulus", dest, via: Nothing }) drumDests
      <> map (\dest -> { machine: "melichthys", dest, via: Nothing }) headDests
  headDests = nubEq do
    r <- st.table
    case r.source of
      RM.SOdonusHead _ -> map _.dest (filter _.on r.legs)
      _ -> []
  drumDests = nubEq do
    r <- st.table
    case r.source of
      RM.SDrumLane _ -> map _.dest (filter _.on r.legs)
      _ -> []

-- | The hardware itself, which Bosun cannot see: the ES-9 on the USB bus
-- | (es9-daemon's word, by the rig's checks), the FH-2 among the MIDI ports. No restart: a device is
-- | plugged in, not restarted.
deviceLamps :: State -> Array FlowView.DaemonLamp
deviceLamps st = es9 <> fh2
  where
  es9 = case st.doctor >>= Array.find (\c -> c.name == "ES-9 present") of
    Just c ->
      [ device "es9" (if c.status == "ok" then Bosun.Up else if c.status == "down" then Bosun.Down else Bosun.Coming)
          ("es9-daemon · " <> c.detail)
          (if c.status == "ok" then "es9-daemon is driving the ES-9" else if c.status == "down" then "es9-daemon has lost the ES-9: unplugged, or the rack is off" else "the ES-9: " <> c.status) ]
    Nothing -> []
  fh2
    | st.portsRead =
        let on = hasFh2 st.ports
        in [ device "fh2" (if on then Bosun.Up else Bosun.Down) "Web MIDI · the FH-2's port"
               (if on then "the FH-2 is on USB" else "the FH-2 is not on USB") ]
    | otherwise = []
  device node lp title caption = { node, lamp: lp, title, service: Nothing, label: "", caption, button: Nothing, tip: "" }

-- | Bosun's word on every daemon, at each place it stands on the chart
-- | (`Bosun.placesOf`): its state, or how its last restart went.
serviceLamps :: State -> Array FlowView.DaemonLamp
serviceLamps st = do
  sv <- maybe [] _.services st.bosun
  node <- Bosun.placesOf sv.id
  pure (serviceLamp st node sv)

serviceLamp :: State -> String -> Bosun.Service -> FlowView.DaemonLamp
serviceLamp st node sv =
  { node, lamp: Bosun.lampOf sv
  , title: "Bosun · " <> sv.id <> ": " <> stateText st sv
  , service: Just sv.id
  -- a machine's lamp is its page server's; a node named for its daemon
  -- needs no name repeated
  , label: if String.take 2 node == "m:" then "page"
      else if Just sv.id == nodeName node then ""
      else sv.id
  , caption: case askedOf st sv.id of
      Just Bosun.Waiting -> "asked…"
      Just Bosun.NothingMoved -> "Bosun said yes, but nothing moved"
      _ -> stateText st sv
  , button: Bosun.buttonOf sv <#> \b ->
      { verb: Bosun.verbOf b, glyph: glyphOf b
      , live: maybe false (\h -> h.desired == "up") st.bosun && askedOf st sv.id /= Just Bosun.Waiting }
  , tip: maybe "" (buttonTip sv.id) (Bosun.buttonOf sv)
  }

glyphOf :: Bosun.Button -> String
glyphOf = case _ of
  Bosun.Park -> "‖"
  _ -> "↻"

-- | What a lamp's button does, said before it is pressed.
buttonTip :: String -> Bosun.Button -> String
buttonTip id = case _ of
  Bosun.Restart -> "Restart " <> id <> ". " <> Bosun.restartTip id
  Bosun.Relaunch -> "Relaunch " <> id <> ": Bosun tries it again, with its tries renewed." <> (if id == "fh2-daemon" then " Power the FH-2 on first." else "")
  Bosun.Park -> "Park " <> id <> ": stop trying it now. Bosun keeps it down until it is relaunched here."

-- | A daemon's state, its restarts, and the doctor's word on its control
-- | socket where it has one (Bosun can say it runs, not that it answers).
-- | The service a fixed node is named for, where it is.
nodeName :: String -> Maybe String
nodeName = case _ of
  "engine" -> Just "architeuthis"
  "diaphus" -> Just "diaphus"
  "d-es9" -> Just "es9-daemon"
  "d-dirt" -> Just "superdirt"
  _ -> Nothing

stateText :: State -> Bosun.Service -> String
stateText st sv = status <> (if sv.gaveUp then ", gave up" else "")
  <> (if sv.restarts > 0 then " · " <> show sv.restarts <> " restart" <> (if sv.restarts == 1 then "" else "s") else "")
  <> (if maybe false (elem sv.id <<< RigChecks.refusing) st.doctor then " · its socket does not answer" else "")
  where
  status
    | sv.parked = "parked"
    | Just on <- sv.waitingOn = "waiting on " <> on
    | otherwise = sv.state

-- | How the last restart asked of a service went, if one was asked.
askedOf :: State -> String -> Maybe Bosun.Outcome
askedOf st id = Bosun.outcome st.now st.bosun <$> find (\a -> a.service == id) st.asked

-- | Above the chart, in the X-ray: who watches the rig (Bosun, the rig's checks),
-- | the group's raise and lower, and any daemon with no place on the chart.
-- | The chart's lens, in the address: the X-ray keeps the Atlantis page's
-- | old `#atlantis`, so links to it still land there.
lensOfHash :: String -> FlowView.Lens
lensOfHash = case _ of
  "atlantis" -> FlowView.XRay
  "storage" -> FlowView.Storage
  _ -> FlowView.Flowing

hashOfLens :: FlowView.Lens -> String
hashOfLens = case _ of
  FlowView.XRay -> "atlantis"
  FlowView.Storage -> "storage"
  FlowView.Flowing -> ""

-- | The storage lens's key: how long each kind of keeping lasts.
storageStrip :: forall m. H.ComponentHTML Action () m
storageStrip =
  HH.div [ cls "xray-strip" ]
    [ HH.span [ cls "xray-note" ] [ HH.text "What each part keeps, and how long it lasts:" ]
    , item "k-lost" "in memory" "gone when the process stops"
    , item "k-disk" "on disk" "a file on this machine"
    , item "k-browser" "in this browser" "per address: another port sees none of it"
    , item "k-versioned" "in Amphora" "versioned; old versions stay reachable"
    ]
  where
  item k name note = HH.span [ cls "xray-chip" ] [ HH.span [ cls ("xray-st " <> k) ] [ HH.text name ], HH.span [ cls "xray-note" ] [ HH.text note ] ]

xrayStrip :: forall m. State -> H.ComponentHTML Action () m
xrayStrip st = case st.bosun of
  Nothing ->
    HH.div [ cls "xray-strip" ]
      [ HH.span [ cls "xray-st down" ] [ HH.text "Bosun :3994" ]
      , HH.span [ cls "xray-note" ] [ HH.text "out of reach: no daemon can be shown or restarted from here. Start the Atlantis group's supervisor and the X-ray fills in." ]
      ]
  Just h ->
    HH.div [ cls "xray-strip" ]
      ( [ HH.span [ cls "xray-st up", HP.title "The Atlantis group's supervisor" ] [ HH.text "Bosun :3994" ]
        , HH.span [ cls "xray-note" ] [ HH.text (if h.desired == "up" then "raised: it keeps the rig running" else "held: nothing is started or kept up") ]
        , groupButtons h
        ]
          <> map (svcChip h) (filter (\sv -> sv.id `elem` Bosun.watchers) h.services)
          <> doctorNote
          <> unplacedChips h
      )
  where
  groupButtons h
    | h.desired /= "up" = HH.button [ cls "btn small", HE.onClick \_ -> RigGroup "up" ] [ HH.text "Raise the rig" ]
    | st.confirmingDown =
        HH.span [ cls "xray-confirm" ]
          [ HH.text "Stop every daemon? "
          , HH.button [ cls "btn small alarm", HE.onClick \_ -> RigGroup "down" ] [ HH.text "Lower the rig" ]
          , HH.button [ cls "btn small", HE.onClick \_ -> ConfirmDown false ] [ HH.text "Keep it up" ]
          ]
    | otherwise = HH.button [ cls "btn small", HE.onClick \_ -> ConfirmDown true ] [ HH.text "Lower the rig…" ]
  doctorNote = case st.doctor of
    Nothing -> [ HH.span [ cls "xray-note" ] [ HH.text "the rig's checks (/api/rig/checks) do not answer: the ES-9's lamp is unknown" ] ]
    Just cs -> maybe [] (\why -> [ HH.span [ cls "xray-note" ] [ HH.text ("looper latency: " <> why) ] ]) (RigChecks.latencyStale cs)
  -- nothing Bosun runs is hidden: a daemon not yet placed on the chart
  unplacedChips h =
    let rest = filter (\sv -> null (Bosun.placesOf sv.id) && not (sv.id `elem` Bosun.watchers)) h.services
    in if null rest then [] else [ HH.span [ cls "xray-note" ] [ HH.text "not on the chart:" ] ] <> map (svcChip h) rest
  svcChip _ sv =
    let l = serviceLamp st "" sv
    in
      HH.span [ cls "xray-chip" ]
        ( [ HH.span [ cls ("xray-st" <> lampCls l.lamp), HP.title l.title ] [ HH.text (sv.id <> " · " <> l.caption) ] ]
          <> case l.button of
            Just b -> [ HH.button [ cls "btn small", HP.disabled (not b.live), HP.title l.tip, HE.onClick \_ -> RigControl b.verb sv.id ] [ HH.text b.glyph ] ]
            Nothing -> []
        )
  lampCls = case _ of
    Bosun.Up -> " up"
    Bosun.Coming -> " coming"
    Bosun.Down -> " down"

topBar :: forall m. State -> H.ComponentHTML Action () m
topBar st =
  HH.header [ cls "top" ]
    [ HH.div [ cls "row" ]
        -- The brand is the way home (the landing); the tabs are the other views.
        ( [ HH.a
              [ cls "brand", HP.href "#", HP.title "Triggerfish: home", HP.attr (AttrName "aria-current") "page" ]
              [ HH.text "Triggerfish" ]
        -- The views, one at a time: the chart through each of its three
        -- lenses, the routing grids, the Geode mixer. Each is an address, so
        -- a bookmark or a link lands on it.
        , HH.nav [ cls "tabs", HP.attr (AttrName "aria-label") "Views" ]
            if Web.onTheWeb then
            -- trigger-fish.app: the chart and the synths, and the Gazette
            [ tab (onChart FlowView.Flowing) "#" "Flow" "What plays, and where it goes."
            , tab st.mixerOpen "#geode" "Mixer" "The Geode synths' levels, sends and effects."
            , HH.a [ cls "tab", HP.href "/cenote.html", HP.target "atlantis-cenote", HP.title "Cenote: shape the Geode synths' sounds, and play them" ] [ HH.text "Cenote" ]
            , HH.a [ cls "tab about", HP.href "/gazette.html", HP.target "atlantis-about" ] [ HH.text "About" ]
            ]
            else
            [ tab (onChart FlowView.Flowing) "#" "Flow" "What plays, and where it goes."
            , tab (onChart FlowView.XRay) "#atlantis" "X-ray" "The rig's processes on its whole skeleton: each one's state and restart, with the flow faded behind."
            , tab (onChart FlowView.Storage) "#storage" "Storage" "What each part keeps, and how long it lasts, on the same skeleton as the X-ray."
            , tab st.matrix "#routing" "Routing" "Where each voice, lane and instrument plays."
            , tab st.mixerOpen "#geode" "Mixer" "The Geode synths' levels, sends and effects."
            , HH.a [ cls "tab", HP.href "/cenote.html", HP.target "atlantis-cenote", HP.title "Cenote: shape the Geode synths' sounds, and play them" ] [ HH.text "Cenote" ]
            , HH.a [ cls "tab about", HP.href "/about.html", HP.target "atlantis-about" ] [ HH.text "About" ]
            ]
        , HH.span [ cls "spacer" ] []
        , maybe (HH.text "") (TempoWidget.view (Just { bump: BumpTempo, set: SetTempo })) st.clock
        , if Web.onTheWeb then HH.text "" else linkHealth st
        , HH.button [ cls "btn", HE.onClick \_ -> StopAll, HP.disabled (not (Array.any (playing st) machines)) ] [ HH.text "■ Stop all" ]
        , HH.button [ cls "btn alarm", HE.onClick \_ -> Hush ] [ HH.text "Hush" ]
        ]
        )
    -- the web is always Solo, and has no rig to draw or open voices on
    , if Web.onTheWeb then HH.text "" else machineBar st
    ]
  where
  onChart l = not st.matrix && not st.mixerOpen && st.lens == l
  tab on href label tip =
    HH.a
      ( [ cls ("tab" <> if on then " on" else ""), HP.href href, HP.title tip ]
          <> (if on then [ HP.attr (AttrName "aria-current") "page" ] else [])
      )
      [ HH.text label ]

-- | Set the tempo for every page, and for Link if the rig is up; shown at
-- | once rather than on the next tick.
setTempo :: forall o m. MonadAff m => Number -> H.HalogenM State Action () o m Unit
setTempo n = do
  st <- H.get
  let bpm = Tempo.clampTempo n
  for_ st.rig \bin -> liftEffect do
    Tempo.set bin bpm
    Clock.setFreeBaseline (Binnacle.clock bin) { startMicros: st.freeT0, tempo: bpm }
  H.modify_ _ { tempo = bpm, freeTempo = bpm }

-- | The bar under the top row: the rig's mode, then the chart's lens and its
-- | views. The machines themselves are on the chart.
machineBar :: forall m. State -> H.ComponentHTML Action () m
machineBar st =
  HH.div [ cls "mbar" ]
    ( [ HH.div [ cls "seg", HP.attr (AttrName "role") "group", HP.attr (AttrName "aria-label") "Mode" ]
          [ seg "Solo" Solo, seg "Atlantis" Atlantis ]
      -- then the view's own controls: the chart's toggles, the routing's
      -- grids (and the drums' fold), nothing yet for the mixer
      , HH.span [ cls "spacer" ] []
      ] <> viewControls
    )
  where
  viewControls = case unit of
    _
      | st.matrix ->
          [ HH.label [ cls "fold", HP.title "show Balistes's lanes routed exactly alike as one row; a click in it routes them all" ]
              [ HH.input [ HP.type_ HP.InputCheckbox, HP.checked st.foldDrums, HE.onChecked FoldDrums ]
              , HH.text " lanes alike as one"
              ]
          ]
      | st.mixerOpen -> []
      | otherwise ->
          [ HH.div [ cls "toggles", HP.attr (AttrName "role") "group", HP.attr (AttrName "aria-label") "The chart's views" ]
              [ toggle "Relays" "Draw Diaphus, which delivers every MIDI note the rig sends." st.relays ShowRelays
              , toggle "Every voice" "Open every machine into its voices: one line per channel, head or lane." st.allVoices ShowAllVoices
              ]
          ]
  toggle label tip on act =
    HH.button
      [ cls (if on then "on" else "")
      , HP.attr (AttrName "aria-pressed") (if on then "true" else "false")
      , HP.title tip
      , HE.onClick \_ -> act (not on)
      ]
      [ HH.text label ]
  seg label m =
    HH.button
      [ cls (if st.mode == m then "on" else "")
      , HP.attr (AttrName "aria-pressed") (if st.mode == m then "true" else "false")
      , HP.title case m of
          Solo -> "Solo: each page plays through MIDI on this computer."
          Atlantis -> "Atlantis: the rig plays; pages send it what to play."
      , HE.onClick \_ -> SetMode m
      ]
      [ HH.text label ]

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< H.ClassName

rigUrl :: String
rigUrl = "ws://127.0.0.1:3012/ws"

-- | Vetula's cards' channels, from the stage's cards the router reads.
-- | Vetula's cards in the routing table: a row for each card channel that has
-- | none (its default, saved), and the rig told where each channel plays, as
-- | `vetula/routing` on the stage, which its card player reads. Only once the
-- | ports are known (a leg resolves to a port by name), and only on a change.
syncCards :: forall o. M o Unit
syncCards = do
  st <- H.get
  unless (Array.null st.ports) do
    let s = VetulaSync.sync st.ports st.router (isJust st.stageCards) st.table
    when (s.table /= st.table) do
      liftEffect $ RStore.save s.table
      H.modify_ _ { table = s.table }
    when (st.vetulaSent /= Just s.json) $ for_ st.rig \bin -> do
      liftEffect $ Transport.send (Binnacle.socket bin) (VetulaSync.stageLine s.json)
      H.modify_ _ { vetulaSent = Just s.json }
