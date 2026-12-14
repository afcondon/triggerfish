-- | **Cenote**: the flooded cave the Geode synths live in, one to a chamber
-- | (docs/kb/plans/cenote.md, AC 2026-12-12). Where a synth's sound is
-- | shaped and played; the machines decide what is played.
-- |
-- | The chambers sit side by side, each nearly a window wide, in a
-- | horizontal scroll; the jump strip names them all. Synths and kits have a
-- | tab each, since a kit is sixteen Obsidians and wants its pads.
-- |
-- | A chamber holds the synth's sheet (`Geode.Rack`, the same editor the
-- | routing grid opened), the voices that can reach it as buttons that make
-- | the routing grid's own edits, and a keyboard that plays it here, on this
-- | page's own Geode, at a chosen gate length.
-- |
module Triggerfish.Cenote (component) where

import Prelude

import Data.Array (filter, findIndex, mapWithIndex, null, range, (!!))
import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Int (fromString, round, toNumber)
import Effect (Effect)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Effect.Aff (Milliseconds(..), attempt, delay)
import Data.Number as Number
import Web.Event.Event (preventDefault)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Query.Event (eventListener)
import Halogen.Subscription as HS
import Reef.Balistes.Pattern as P
import Triggerfish.Geode as Geode
import Triggerfish.Geode.Firmware (Firmware(..), firmwareFromKey, firmwareKey, firmwareLabel, isKit, isParts, partEngines)
import Triggerfish.Geode.Parts as Parts
import Triggerfish.Geode.Panels (Panels)
import Triggerfish.Geode.Panels as GeodePanels
import Triggerfish.Geode.Rack (SynthEdit(..))
import Triggerfish.Geode.Rack as Rack
import Triggerfish.Geode.ModPanel as ModPanel
import Triggerfish.Geode.Twister as Tw
import Triggerfish.Geode.Presets as Presets
import Data.String as Str
import Triggerfish.Geode.Modulation as Modulation
import Helm.Twister as HT
import Helm.Twister.Guard as Guard
import Helm.WebMIDI as WebMIDI
import Binnacle.Midi as Midi
import Data.Map (Map)
import Data.Map as Map
import Effect.Timer (setInterval)
import Triggerfish.Geode.Synth (Synth)
import Triggerfish.Geode.Instruments as Instruments
import Triggerfish.Geode.Synth as Synth
import Triggerfish.Route as Route
import Triggerfish.Routing.Edit (Edit(..))
import Triggerfish.Routing.Edit as RE
import Triggerfish.Routing.Model as RM
import Triggerfish.Routing.Store as RStore
import Triggerfish.Tempo as Tempo
import Vetula.SvgCoord (isFormField)
import Web.HTML (window)
import Web.HTML.Window as Window
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.KeyboardEvent.EventTypes as KET

data Tab = Synths | Kits

derive instance Eq Tab

type State =
  { tab :: Tab
  , synths :: Array Synth
  , panels :: Panels
  , table :: RM.Table
  -- the chamber the keyboard plays, and the one last jumped to
  , current :: Maybe String
  -- a kit's chosen pad, by kit; and a parts synth's chosen part, whose
  -- sound the chamber shows (`Geode.Parts.view`)
  , pads :: Object.Object Int
  , parts :: Object.Object Int
  -- how long a note from the keyboard holds, ms; and its octave
  , gateMs :: Number
  , octave :: Int
  -- the synth beeping its C on the beat, to hear an edit as it is made; and
  -- a count that ends a beeping loop when it moves on
  , beeping :: Maybe String
  , beepRun :: Int
  -- the tempo the pages share, for the beeping
  , bpm :: Number
  -- this browser's presets; the name typed for "save as"; and the sound a
  -- chosen preset replaced, to take it back
  , presets :: Array Presets.Preset
  , presetName :: String
  , undo :: Maybe { synth :: String, part :: Int, sound :: Presets.Sound }
  -- the chamber whose "delete my presets" has been pressed once, waiting
  -- for the second press that does it
  , wiping :: Maybe String
  -- the Twister on its bank 4 (`Triggerfish.Geode.Twister`): the port, the
  -- synth it is showing, each encoder's mode, and what the device last said
  -- and was last shown
  , twister ::
      { out :: Maybe Midi.MidiOut
      , synth :: Maybe String
      , modes :: Map Int Tw.Mode
      , heard :: Map Int Int
      , lit :: Map Int Tw.Look
      }
  }

data Action
  = Init
  | SynthsStored
  | RoutingStored
  | TempoStored
  | FromHash String
  | ShowTab Tab
  | Jump String
  | Focus String
  | EditSynth SynthEdit
  -- an edit to the synth itself, not to its shown part: a part's place
  | EditWhole SynthEdit
  | ChoosePad String Int
  | ChoosePart String Int
  -- a part of `mixed-parts` onto another engine, on that engine's "init"
  | ChooseEngine String String
  | Route RM.Source String Boolean
  | Play String Int
  | SetGate Number
  | Octave Int
  | Beep String
  | PresetsStored
  | ChoosePreset String String
  | TweenTo String String
  | SavePreset String
  | SaveAs String
  | TypeName String
  | Undo
  | RestoreDefaults String
  | Wipe String
  | TwisterMsg HT.TwisterMsg
  | TwisterOut Midi.MidiOut
  | Frame
  | KeyDown KE.KeyboardEvent

component :: forall q i o m. MonadAff m => H.Component q i o m
component = H.mkComponent
  { initialState: \_ -> { tab: Synths, synths: [], panels: Object.empty, table: [], current: Nothing, pads: Object.empty, parts: Object.empty, gateMs: 400.0, octave: 4, beeping: Nothing, beepRun: 0, bpm: 120.0, presets: [], presetName: "", undo: Nothing, wiping: Nothing
                  , twister: { out: Nothing, synth: Nothing, modes: Map.empty, heard: Map.empty, lit: Map.empty } }
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Init }
  }

-- ---------------------------------------------------------------------------
-- Actions
-- ---------------------------------------------------------------------------

handleAction :: forall o m. MonadAff m => Action -> H.HalogenM State Action () o m Unit
handleAction = case _ of
  Init -> do
    { emitter, listener } <- liftEffect HS.create
    _ <- H.subscribe emitter
    handleAction SynthsStored
    handleAction RoutingStored
    handleAction TempoStored
    liftEffect $ Synth.onChange (HS.notify listener SynthsStored)
    handleAction PresetsStored
    liftEffect $ Presets.onChange (HS.notify listener PresetsStored)
    liftEffect $ RStore.onChange (HS.notify listener RoutingStored)
    liftEffect $ Tempo.onChange (HS.notify listener TempoStored)
    win <- liftEffect window
    void $ H.subscribe $ eventListener KET.keydown (Window.toEventTarget win) (map KeyDown <<< KE.fromEvent)
    panels <- liftAff (attempt GeodePanels.load)
    for_ panels \ps -> H.modify_ _ { panels = ps }
    hash <- liftEffect Route.readHash
    handleAction (FromHash hash)
    liftEffect $ Route.onHashChange (HS.notify listener <<< FromHash)
    -- The Twister, through Helm's guard (a push always nudges its encoder),
    -- and a frame that keeps its rings in step with the page.
    liftEffect $ Midi.requestAccess \maccess -> for_ maccess \access -> do
      feed <- Guard.guarded Guard.timing (HS.notify listener <<< TwisterMsg)
      twIn <- Midi.findInput access twisterPortName
      for_ twIn \inp -> void $ Midi.onMessage inp \m -> for_ (HT.parse [ m.status, m.data1, m.data2 ]) feed
      twOut <- Midi.findOutput access twisterPortName
      for_ twOut (HS.notify listener <<< TwisterOut)
    void $ liftEffect $ setInterval 50 (HS.notify listener Frame)

  SynthsStored -> do
    xs <- liftEffect Instruments.load
    H.modify_ _ { synths = xs }

  RoutingStored -> do
    mtbl <- liftEffect RStore.load
    for_ mtbl \t -> H.modify_ _ { table = t }

  -- the Magnetite on this page keeps the tempo the pages share
  TempoStored -> do
    bpm <- liftEffect Tempo.load
    for_ bpm \t -> do
      liftEffect (Geode.followTempo t)
      H.modify_ _ { bpm = t }

  -- `#mica` opens on Mica's chamber, on whichever tab holds it; `#odonus/3`
  -- on part 3 of a parts synth (a machine's SOUND modal links so)
  FromHash h -> do
    st <- H.get
    let
      { name, part } = case Str.split (Str.Pattern "/") h of
        [ n, p ] -> { name: n, part: fromString p }
        _ -> { name: h, part: Nothing }
    for_ (Synth.find name st.synths) \s -> do
      H.modify_ _ { tab = if isKit s.firmware then Kits else Synths }
      for_ part \n -> when (isParts s.firmware) (H.modify_ \x -> x { parts = Object.insert s.name n x.parts })
      handleAction (Jump s.name)

  ShowTab t -> do
    H.modify_ _ { tab = t }
    st <- H.get
    for_ (Array.head (onTab st)) \s -> handleAction (Jump s.name)

  Jump name -> do
    handleAction (Focus name)
    liftEffect (Route.writeHash name)
    liftEffect (scrollToChamber (chamberId name))

  -- the chamber the keyboard plays; its synth starts loading now, so the
  -- first note sounds
  Focus name -> do
    st <- H.get
    unless (st.current == Just name) do
      H.modify_ _ { current = Just name }
      liftEffect (Geode.warm name)

  -- through the views: on a parts synth the edit lands in its shown part
  EditSynth e -> do
    st <- H.get
    keepSynths (Parts.withViews (partOf st) (Rack.applyEdit e) st.synths)
    case e of
      AddSynth f -> do
        let name = Rack.newName f st.synths
        H.modify_ _ { tab = if isKit f then Kits else Synths }
        handleAction (Jump name)
      _ -> pure unit

  EditWhole e -> do
    st <- H.get
    keepSynths (Rack.applyEdit e st.synths)

  -- a part chosen is a part shown, and the Twister's encoders start again
  -- on its values
  ChoosePart name n -> do
    H.modify_ \st -> st { parts = Object.insert name n st.parts, wiping = Nothing }
    handleAction (Focus name)

  ChooseEngine name key -> do
    st <- H.get
    let n = partOf st name
    for_ (firmwareFromKey key) \e -> for_ (Presets.lookup e "init" st.presets) \p ->
      keepSynths (Instruments.useEngineSound name n e (Presets.presetSound p) st.synths)

  -- a pad chosen is a pad heard, as on a drum machine: on its own key
  ChoosePad kit n -> do
    H.modify_ \st -> st { pads = Object.insert kit n st.pads }
    st <- H.get
    for_ (Synth.find kit st.synths) \s ->
      handleAction (Play kit (maybe (P.laneNote (n - 1)) round (Object.lookup ("pad" <> show n <> ".key") s.patch)))

  -- A voice button: the routing grid's own edits, on the one table every
  -- page reads. On adds a leg to the synth; off removes every leg to it.
  Route src name on -> do
    st <- H.get
    let
      es =
        if on then [ AddLeg src ("geode-" <> name) ]
        else map (\x -> RemoveLeg src x.i) (Array.reverse (legsTo st.table src name))
      step t e = fromMaybe t (RE.apply { ports: [], sampleSets: [] } e t)
      t' = foldl step st.table es
    liftEffect (RStore.save t')
    H.modify_ _ { table = t' }

  Play name note -> do
    st <- H.get
    handleAction (Focus name)
    liftEffect (Geode.playPart name (partOf st name) { note, velocity: 100, delayMs: 0.0, durMs: st.gateMs })

  -- Beep: the keyboard's C, on the beat, until pressed again (or another
  -- chamber's is). A note longer than a beat waits for as many beats as it
  -- needs, so its release is heard before the next.
  Beep name -> do
    st <- H.get
    let run = st.beepRun + 1
    H.modify_ _ { beeping = if st.beeping == Just name then Nothing else Just name, beepRun = run }
    when (st.beeping /= Just name) do
      handleAction (Focus name)
      void $ H.fork $ beepLoop name run

  -- The Twister's bank 4 is Cenote's: the others are Odonus's and Selene's.
  TwisterMsg msg -> case msg of
    HT.Turn k v | k.layer == Tw.layer -> do
      H.modify_ \s -> s { twister = s.twister { heard = Map.insert k.index v s.twister.heard } }
      st <- H.get
      for_ (join (twisterControls st !! k.index)) \c -> for_ (c.turn v) twisterAct
      paintTwister
    HT.Press k | k.layer == Tw.layer -> do
      -- the guard swallowed the push's nudge, so the device sits a click
      -- from its ring: forget both, and the ring is put back
      H.modify_ \s -> s { twister = s.twister { heard = Map.delete k.index s.twister.heard, lit = Map.delete k.index s.twister.lit } }
      st <- H.get
      for_ (join (twisterControls st !! k.index)) \c -> for_ c.press twisterAct
      paintTwister
    _ -> pure unit

  TwisterOut out -> do
    H.modify_ \s -> s { twister = s.twister { out = Just out, lit = Map.empty } }
    paintTwister

  Frame -> paintTwister

  PresetsStored -> do
    lib <- liftEffect Presets.load
    H.modify_ _ { presets = lib }

  -- A preset replaces the sound wholesale, and the one it replaced is kept
  -- for Undo. The Twister's encoders start again on their values.
  ChoosePreset name pname -> do
    st <- H.get
    for_ (findView st name) \s -> for_ (Presets.lookup s.firmware pname st.presets) \p -> do
      H.modify_ \x -> x
        { undo = Just { synth: name, part: partOf st name, sound: Presets.soundOf s }
        , twister = if x.twister.synth == Just name then x.twister { modes = Map.empty, heard = Map.empty } else x.twister
        }
      handleAction (EditSynth (UseSound name (Presets.presetSound p)))

  -- the sound to tween to, as the preset is now; "" for none
  TweenTo name pname -> do
    st <- H.get
    for_ (findView st name) \s ->
      handleAction (EditSynth (SetTween name (Presets.lookup s.firmware pname st.presets <#> \p -> { name: p.name, patch: p.patch })))

  SavePreset name -> do
    st <- H.get
    for_ (findView st name) \s -> for_ s.preset \pname ->
      keepPreset { name: pname, firmware: s.firmware, patch: s.patch, mod: s.mod, tween: s.tween }

  SaveAs name -> do
    st <- H.get
    let pname = Str.trim st.presetName
    for_ (findView st name) \s ->
      when (pname /= "" && isNothing (Presets.lookup s.firmware pname st.presets)) do
        keepPreset { name: pname, firmware: s.firmware, patch: s.patch, mod: s.mod, tween: s.tween }
        H.modify_ _ { presetName = "" }
        handleAction (EditSynth (UseSound name ((Presets.soundOf s) { preset = Just pname })))

  TypeName t -> H.modify_ _ { presetName = t }

  RestoreDefaults name -> do
    st <- H.get
    for_ (findView st name) \s -> replaceLibrary (Presets.restoreDefaults s.firmware st.presets)

  -- pressed once it asks, naming how many it will delete; pressed again it
  -- deletes them
  Wipe name -> do
    st <- H.get
    if st.wiping /= Just name then H.modify_ _ { wiping = Just name }
    else for_ (findView st name) \s -> do
      H.modify_ _ { wiping = Nothing }
      replaceLibrary (Presets.wipe s.firmware st.presets)

  Undo -> do
    st <- H.get
    for_ st.undo \u -> do
      -- back to the part the preset was chosen on (any other synth ignores it)
      H.modify_ \x -> x { undo = Nothing, parts = Object.insert u.synth u.part x.parts }
      handleAction (EditSynth (UseSound u.synth u.sound))

  SetGate ms -> H.modify_ _ { gateMs = ms }
  Octave d -> H.modify_ \st -> st { octave = clampOctave (st.octave + d) }

  -- The computer keyboard plays the current chamber, as a piano: A W S E D
  -- F T G Y H U J K from C; Z and X step the octave.
  KeyDown ke -> do
    st <- H.get
    let plain = not (KE.ctrlKey ke || KE.metaKey ke || KE.altKey ke || KE.repeat ke)
    typing <- liftEffect (isFormField (KE.toEvent ke))
    when (plain && not typing) case KE.key ke of
      "z" -> handleAction (Octave (-1))
      "x" -> handleAction (Octave 1)
      " " -> do
        liftEffect (preventDefault (KE.toEvent ke))
        for_ st.current \name -> unless (Array.any (\x -> x.name == name && isKit x.firmware) st.synths) (handleAction (Beep name))
      k -> for_ st.current \name -> for_ (findIndex (_ == k) pianoKeys) \i ->
        handleAction (Play name (keyNote st name i))

keepSynths :: forall o m. MonadAff m => Array Synth -> H.HalogenM State Action () o m Unit
keepSynths synths = do
  liftEffect do
    Synth.save synths
    Geode.refresh
  H.modify_ _ { synths = synths }

replaceLibrary :: forall o m. MonadAff m => Array Presets.Preset -> H.HalogenM State Action () o m Unit
replaceLibrary lib = do
  liftEffect (Presets.save lib)
  H.modify_ _ { presets = lib }

keepPreset :: forall o m. MonadAff m => Presets.Preset -> H.HalogenM State Action () o m Unit
keepPreset p = do
  st <- H.get
  let lib = Presets.put p st.presets
  liftEffect (Presets.save lib)
  H.modify_ _ { presets = lib }

-- | The encoders as the page stands: the current chamber's synth, or none
-- | for a kit.
twisterControls :: State -> Array (Maybe Tw.Control)
twisterControls st = case twisterSynth st of
  Just s -> Tw.surface (panelsFor st s.name) st.twister.modes s
  Nothing -> []

-- | The current chamber's synth as its chamber shows it: a parts synth's
-- | chosen part.
twisterSynth :: State -> Maybe Synth
twisterSynth st = st.current >>= \name -> Array.find (\s -> s.name == name && not (isKit s.firmware)) st.synths <#> \s -> Parts.view (partOf st name) s

-- | What the Twister is showing, part and all: another part is another page.
twisterKey :: State -> Maybe String
twisterKey st = twisterSynth st <#> \s -> s.name <> (if isPartsSynth st s.name then "#" <> show (partOf st s.name) else "")

-- | A parts synth's chosen part, from 1.
partOf :: State -> String -> Int
partOf st name = fromMaybe 1 (Object.lookup name st.parts)

-- | A synth as its chamber shows it: a parts synth as its chosen part.
findView :: State -> String -> Maybe Synth
findView st name = Parts.view (partOf st name) <$> Synth.find name st.synths

isPartsSynth :: State -> String -> Boolean
isPartsSynth st name = maybe false (isParts <<< _.firmware) (Synth.find name st.synths)

-- | The params a chamber draws: a part's are the Obsidian knobs a part takes.
panelsFor :: State -> String -> Panels
panelsFor st name = if isPartsSynth st name then Parts.partPanels st.panels else st.panels

twisterAct :: forall o m. MonadAff m => Tw.Act -> H.HalogenM State Action () o m Unit
twisterAct = case _ of
  Tw.Edit e -> handleAction (EditSynth e)
  Tw.SetMode i m -> H.modify_ \s -> s { twister = s.twister { modes = Map.insert i m s.twister.modes } }

-- | Bring the device's rings and colours to the page. A new synth under the
-- | hand starts every encoder on its value, and the device's positions no
-- | longer mean anything.
paintTwister :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
paintTwister = do
  st0 <- H.get
  let shown = twisterKey st0
  when (shown /= st0.twister.synth) $
    H.modify_ \s -> s { twister = s.twister { synth = shown, modes = Map.empty, heard = Map.empty } }
  st <- H.get
  for_ st.twister.out \out -> do
    let
      controls = twisterControls st
      padded = controls <> Array.replicate (HT.encodersPerLayer - Array.length controls) Nothing
      r = Tw.paint padded { heard: st.twister.heard, lit: st.twister.lit }
    unless (null r.writes) do
      liftEffect $ for_ r.writes \w -> WebMIDI.send out case w of
        Tw.Ring k p -> HT.ring k p
        Tw.Colour k h -> HT.colour k h
        Tw.Bright k ring col -> HT.ringBrightness k ring <> HT.colourBrightness k col
      H.modify_ \s -> s { twister = s.twister { lit = r.lit } }

twisterPortName :: String
twisterPortName = "Twister"

beepLoop :: forall o m. MonadAff m => String -> Int -> H.HalogenM State Action () o m Unit
beepLoop name run = do
  st <- H.get
  when (st.beepRun == run) do
    let
      beatMs = 60000.0 / st.bpm
      beats = max 1.0 (Number.ceil ((st.gateMs + 100.0) / beatMs))
    liftEffect (Geode.playPart name (partOf st name) { note: 12 * (st.octave + 1), velocity: 100, delayMs: 0.0, durMs: st.gateMs })
    liftAff (delay (Milliseconds (beats * beatMs)))
    beepLoop name run

-- | The note a keyboard key plays on a synth: for a kit, its pads in order
-- | (the key row strikes pads 1 to 13); for a synth, a semitone each from C
-- | of the octave.
keyNote :: State -> String -> Int -> Int
keyNote st name i = case Synth.find name st.synths of
  Just s | isKit s.firmware -> P.laneNote i
  _ -> 12 * (st.octave + 1) + i

pianoKeys :: Array String
pianoKeys = [ "a", "w", "s", "e", "d", "f", "t", "g", "y", "h", "u", "j", "k" ]

clampOctave :: Int -> Int
clampOctave = clamp 1 7

-- | The legs from a source to a synth, with their index among its legs.
legsTo :: RM.Table -> RM.Source -> String -> Array { i :: Int, leg :: RM.Leg }
legsTo tbl src name = filter (\x -> isTo x.leg.dest) (mapWithIndex (\i leg -> { i, leg }) (RM.legsFor tbl src))
  where
  isTo = case _ of
    RM.DGeode d -> d.synth == name
    _ -> false

onTab :: State -> Array Synth
onTab st = filter (\s -> isKit s.firmware == (st.tab == Kits)) st.synths

chamberId :: String -> String
chamberId name = "chamber-" <> name

foreign import scrollToChamber :: String -> Effect Unit

-- ---------------------------------------------------------------------------
-- View
-- ---------------------------------------------------------------------------

render :: forall m. State -> H.ComponentHTML Action () m
render st =
  HH.div [ cls "cenote" ]
    [ HH.header [ cls "top" ]
        [ HH.a [ cls "brand", HP.href "dashboard.html", HP.title "Triggerfish: the Dashboard" ] [ HH.text "Triggerfish" ]
        , HH.h1_ [ HH.text "Cenote" ]
        , HH.div [ cls "seg", HP.attr (HH.AttrName "role") "group", HP.attr (HH.AttrName "aria-label") "Synths or kits" ]
            [ tabButton Synths "Synths", tabButton Kits "Kits" ]
        , HH.nav [ cls "jump", HP.attr (HH.AttrName "aria-label") "Chambers" ]
            ( onTab st <#> \s ->
                HH.button
                  [ cls (if st.current == Just s.name then "on" else ""), HE.onClick \_ -> Jump s.name
                  , HP.title (s.name <> " · " <> firmwareLabel s.firmware) ]
                  [ HH.text s.name ] )
        , HH.span [ cls "spacer" ] []
        , HH.div [ cls "gate", HP.title "how long a note from the keyboard holds" ]
            ( [ HH.span [ cls "field" ] [ HH.text "gate" ] ]
              <> ([ 120.0, 400.0, 1000.0, 3000.0 ] <#> \ms ->
                    HH.button [ cls (if st.gateMs == ms then "on" else ""), HE.onClick \_ -> SetGate ms ] [ HH.text (gateText ms) ]) )
        , HH.div [ cls "octave", HP.title "the keyboard's octave: Z and X" ]
            [ HH.button [ HE.onClick \_ -> Octave (-1) ] [ HH.text "−" ]
            , HH.span [ cls "val" ] [ HH.text ("C" <> show (st.octave - 1)) ]
            , HH.button [ HE.onClick \_ -> Octave 1 ] [ HH.text "+" ]
            ]
        ]
    , HH.main [ cls "cave" ]
        ( map (chamber st) (onTab st)
          <> [ HH.section [ cls "chamber new", HP.id (chamberId "+") ]
                 [ HH.h2 [ cls "name" ] [ HH.text "+ synth" ]
                 , Rack.newSheet { onEdit: EditSynth, onClose: Nothing, jacks: false, part: Nothing } st.synths ] ] )
    ]
  where
  tabButton t label =
    HH.button
      [ cls (if st.tab == t then "on" else ""), HP.attr (HH.AttrName "aria-pressed") (if st.tab == t then "true" else "false")
      , HE.onClick \_ -> ShowTab t ]
      [ HH.text label ]

gateText :: Number -> String
gateText ms = if ms >= 1000.0 then show (ms / 1000.0) <> " s" else show (round ms) <> " ms"

chamber :: forall m. State -> Synth -> H.ComponentHTML Action () m
chamber st whole =
  let
    beeping = st.beeping == Just whole.name
    parts = isParts whole.firmware
    -- what the chamber edits: the synth, or a parts synth's chosen part
    s = Parts.view (partOf st whole.name) whole
    panels = panelsFor st whole.name
  in
  HH.section
    [ cls ("chamber" <> (if st.current == Just s.name then " current" else ""))
    , HP.id (chamberId s.name)
    , HE.onMouseDown \_ -> Focus s.name
    ]
    [ HH.h2 [ cls "name" ] [ HH.text s.name, HH.small_ [ HH.text (firmwareLabel whole.firmware) ] ]
    , if parts then partStrip st whole else HH.text ""
    , presetBar st s
    , if s.firmware == Obsidian then tweenBar st s else HH.text ""
    , if isKit s.firmware then HH.text "" else HH.div [ cls "beepbar" ]
        [ HH.button
            [ cls (if beeping then "beep on" else "beep"), HE.onClick \_ -> Beep s.name
            , HP.title "beep the keyboard's C on the beat, to hear each edit as you make it (space bar)" ]
            [ HH.text (if beeping then "■ beeping C" <> show (st.octave - 1) else "▶ beep C" <> show (st.octave - 1)) ]
        ]
    , if st.current == Just s.name && not (isKit s.firmware) then twisterMap st panels s else HH.text ""
    , voices st whole
    , keyboard st s
    -- a synth's LFOs and envelopes; a kit has none (AC, 2026-12-12)
    , if isKit s.firmware then HH.text "" else ModPanel.view EditSynth s
    , Rack.sheet { onEdit: EditSynth, onClose: Nothing, jacks: true, part: if parts then Just (partOf st whole.name) else Nothing }
        (ChoosePad s.name) (fromMaybe 1 (Object.lookup s.name st.pads)) panels s
    ]

-- | The voices that can reach this synth, lit when they do. A synth takes
-- | the melodic voices (Odonus's heads, Vetula's cards that have routes); a
-- | kit takes Balistes's lanes.
voices :: forall m. State -> Synth -> H.ComponentHTML Action () m
voices st s =
  HH.div [ cls "voices" ]
    ( [ HH.span [ cls "field" ] [ HH.text "played by" ] ] <> map button sources )
  where
  sources
    | isKit s.firmware = map RM.SDrumLane (range 0 15)
    | otherwise = map RM.SOdonusHead (range 0 3) <> cards
  cards = Array.nubEq (filter (isJust <<< RM.cardChannelOf) (map _.source st.table))
  button src =
    let on = not (null (legsTo st.table src s.name))
    in HH.button
         [ cls (if on then "on" else ""), HP.attr (HH.AttrName "aria-pressed") (if on then "true" else "false")
         , HP.title ((if on then "stop sending " else "send ") <> label src <> " to " <> s.name <> partNote src)
         , HE.onClick \_ -> Route src s.name (not on) ]
         [ HH.text (short src) ]
  label = case _ of
    RM.SDrumLane i -> show (i + 1) <> " " <> P.laneName i
    src -> RM.sourceLabel src
  -- on a parts synth a head plays its own part, and anything else part 1
  partNote src
    | isParts s.firmware = case src of
        RM.SOdonusHead h -> ", where it plays part " <> show (Parts.partOfSource (Just h))
        _ -> ", where it plays part 1"
    | otherwise = ""
  short = case _ of
    RM.SDrumLane i -> P.laneName i
    RM.SOdonusHead h -> "Odonus " <> fromMaybe "?" (Array.index [ "I", "II", "III", "IV" ] h)
    src -> RM.sourceLabel src

-- | Two octaves of keys to click; the computer keyboard plays the same.
keyboard :: forall m. State -> Synth -> H.ComponentHTML Action () m
keyboard st s
  -- a kit's pads are the sheet's own: choosing one strikes it
  | isKit s.firmware = HH.text ""
  | otherwise =
      HH.div [ cls "keys" ]
        ( range 0 24 <#> \i ->
            let note = 12 * (st.octave + 1) + i
            in HH.button
                 [ cls (if isBlack i then "black" else "white"), HE.onMouseDown \_ -> Play s.name note
                 , HP.title ("note " <> show note) ]
                 [ HH.text (if i `mod` 12 == 0 then "C" <> show (st.octave - 1 + i / 12) else "") ] )
  where
  isBlack i = (i `mod` 12) `Array.elem` [ 1, 3, 6, 8, 10 ]

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

-- | The Twister's sixteen encoders, as a 4×4 map of what each one holds and
-- | which mode it is in (push an encoder to step it: value, amount, source).
twisterMap :: forall m. State -> Panels -> Synth -> H.ComponentHTML Action () m
twisterMap st panels s =
  HH.div [ cls "twister" ]
    [ HH.span [ cls "field" ] [ HH.text (if isJust st.twister.out then "Twister · bank 4" else "no Twister") ]
    , HH.div [ cls "twgrid", HP.title "the Twister's bank 4: push an encoder to step it from value to amount to source" ]
        ( Array.range 0 15 <#> \i -> case Tw.knobs panels s !! i of
            Nothing -> HH.div [ cls "tw empty" ] []
            Just p ->
              let
                mode = fromMaybe Tw.Value (Map.lookup i st.twister.modes)
                jack = Object.lookup p.name s.mod.jacks
              in
                HH.div [ cls ("tw " <> Tw.modeLabel mode <> maybe "" (\j -> " src-" <> Modulation.sourceKey j.source) jack) ]
                  [ HH.span [ cls "lbl" ] [ HH.text p.label ]
                  , HH.span [ cls "md" ] [ HH.text (Tw.modeLabel mode <> maybe "" (\j -> " · " <> Modulation.sourceLabel j.source) jack) ]
                  ] )
    ]

-- | The chamber's preset: which one the sound came from, marked when it has
-- | moved since, and what can be done about it.
presetBar :: forall m. State -> Synth -> H.ComponentHTML Action () m
presetBar st s =
  let
    mine = Presets.forFirmware s.firmware st.presets
    current = s.preset >>= \n -> Presets.lookup s.firmware n st.presets
    edited = Presets.edited st.presets s
    typed = Str.trim st.presetName
    taken = isJust (Presets.lookup s.firmware typed st.presets)
  in
    HH.div [ cls "presets" ]
      ( [ HH.span [ cls "field" ] [ HH.text "preset" ]
        , HH.select [ HE.onValueChange (ChoosePreset s.name), HP.title "choose a sound: every knob, LFO, envelope and jack is set as it was saved" ]
            ( ( if isNothing current
                  then [ HH.option [ HP.value "", HP.selected true, HP.disabled true ] [ HH.text (maybe "none" (_ <> " (gone)") s.preset) ] ]
                  else [] )
              <> (mine <#> \p -> HH.option [ HP.value p.name, HP.selected (s.preset == Just p.name) ] [ HH.text p.name ]) )
        , if edited then HH.span [ cls "edited", HP.title "edited since it was chosen" ] [ HH.text "\x25CF edited" ] else HH.text ""
        , HH.button [ HE.onClick \_ -> SavePreset s.name, HP.disabled (not edited), HP.title "keep this sound as the preset, over what it was" ] [ HH.text "save" ]
        , HH.button [ HE.onClick \_ -> ChoosePreset s.name (fromMaybe "" s.preset), HP.disabled (not edited), HP.title "back to the preset as saved" ] [ HH.text "revert" ]
        , HH.input [ HP.value st.presetName, HP.placeholder "new name", HE.onValueInput TypeName, cls "name" ]
        , HH.button
            [ HE.onClick \_ -> SaveAs s.name, HP.disabled (typed == "" || taken)
            , HP.title (if taken then "that name is taken: choose another" else "keep this sound as a new preset") ]
            [ HH.text "save as" ]
        ]
        <> ( case st.undo of
               Just u | u.synth == s.name -> [ HH.button [ cls "undo", HE.onClick \_ -> Undo, HP.title "back to the sound before the preset was chosen" ] [ HH.text "undo" ] ]
               _ -> [] )
        <> [ HH.details [ cls "defaults" ]
               [ HH.summary_ [ HH.text "defaults" ]
               , HH.button [ HE.onClick \_ -> RestoreDefaults s.name, HP.title ("bring back the presets " <> firmwareLabel s.firmware <> " ships with, as they shipped; your own are kept") ] [ HH.text "restore defaults" ]
               , let n = Presets.ownCount s.firmware st.presets
                 in HH.button
                      [ cls (if st.wiping == Just s.name then "wipe armed" else "wipe"), HE.onClick \_ -> Wipe s.name, HP.disabled (n == 0)
                      , HP.title ("delete every " <> firmwareLabel s.firmware <> " preset of your own, leaving only the defaults: this cannot be undone") ]
                      [ HH.text (if st.wiping == Just s.name then "delete " <> show n <> " preset" <> (if n == 1 then "" else "s") <> " for good? press again" else "delete my presets too") ]
               ]
           ]
      )

-- | A parts synth's eight parts: choose one to show and edit it (its preset,
-- | sheet, modulation and Twister page are the chamber's), and where the
-- | chosen one sits: its level, pan and output. Odonus's head n plays part n.
partStrip :: forall m. State -> Synth -> H.ComponentHTML Action () m
partStrip st s =
  let
    chosen = partOf st s.name
    specs = GeodePanels.paramsNamed (firmwareKey s.firmware) st.panels
    engine = Parts.engineOf s chosen
    place p = Array.find (\x -> x.name == Parts.paramName chosen p) specs
    label n = fromMaybe "none" (join (map _.preset (s.parts !! (n - 1))))
    head n = if n <= 4 then " · Odonus " <> fromMaybe "" (Array.index [ "I", "II", "III", "IV" ] (n - 1)) else ""
  in
    HH.div [ cls "parts" ]
      [ HH.div [ cls "partsel", HP.attr (HH.AttrName "role") "group", HP.attr (HH.AttrName "aria-label") "The synth's parts" ]
          ( [ HH.span [ cls "field" ] [ HH.text "part" ] ]
            <> (range 1 Synth.partCount <#> \n ->
                  HH.button
                    [ cls (if n == chosen then "on" else ""), HP.attr (HH.AttrName "aria-pressed") (if n == chosen then "true" else "false")
                    , HE.onClick \_ -> ChoosePart s.name n
                    , HP.title ("part " <> show n <> head n <> ": " <> label n) ]
                    [ HH.b_ [ HH.text (show n) ], HH.span [ cls "pname" ] [ HH.text (label n) ] ]) )
      , HH.div [ cls "partplace" ]
          ( ( if s.firmware /= MixedParts then []
              else
                [ HH.label_
                    [ HH.span [ cls "field" ] [ HH.text "engine" ]
                    , HH.select [ HE.onValueChange (ChooseEngine s.name), HP.title "what this part plays on: a new engine starts on its own init sound" ]
                        (partEngines <#> \e -> HH.option [ HP.value (firmwareKey e), HP.selected (e == engine) ] [ HH.text (firmwareLabel e) ])
                    ] ] )
            <> ([ "level", "pan", "out" ] >>= \p -> case place p of
              Nothing -> []
              Just spec ->
                -- a part's output has a default of its own (`Parts.defaultOut`),
                -- which is the strip it sounds on: shown, not "default"
                let value = case p of
                      "out" -> Just (toNumber (Parts.outOf s chosen))
                      _ -> Object.lookup spec.name s.patch
                in [ HH.label_
                       [ HH.span [ cls "field" ] [ HH.text p ]
                       , Rack.control spec value (\v -> EditWhole (SetParam s.name spec.name v))
                       , HH.span [ cls "val" ] [ HH.text (maybe "default" (Rack.readout spec) value) ]
                       ] ] ) )
      ]

-- | An Obsidian sound's tween: the preset it tweens to, and once there is
-- | one, the `tween` knob (0 this sound, 1 that one) with its jack, so an
-- | LFO or an envelope can move between them (`Geode.Tween`).
tweenBar :: forall m. State -> Synth -> H.ComponentHTML Action () m
tweenBar st s =
  HH.div [ cls "tween" ]
    ( [ HH.span [ cls "field" ] [ HH.text "tween to" ]
      , HH.select [ HE.onValueChange (TweenTo s.name), HP.title "a second sound: the tween knob moves between this one (0) and that (1)" ]
          ( [ HH.option [ HP.value "", HP.selected (isNothing s.tween) ] [ HH.text "none" ] ]
            <> (Presets.forFirmware s.firmware st.presets <#> \p ->
                  HH.option [ HP.value p.name, HP.selected (map _.name s.tween == Just p.name) ] [ HH.text p.name ]) )
      ]
      <> case s.tween, Array.find (\p -> p.name == "tween") (GeodePanels.paramsOf Obsidian st.panels) of
           Just _, Just spec ->
             [ HH.table [ cls "geode-patch tweenknob" ]
                 [ Rack.row { onEdit: EditSynth, onClose: Nothing, jacks: true, part: Nothing } s spec ] ]
           _, _ -> []
    )
