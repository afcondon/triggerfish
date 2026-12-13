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

import Data.Array (filter, findIndex, mapWithIndex, null, range)
import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Int (round)
import Effect (Effect)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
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
import Triggerfish.Geode.Firmware (firmwareLabel, isKit)
import Triggerfish.Geode.Panels (Panels)
import Triggerfish.Geode.Panels as GeodePanels
import Triggerfish.Geode.Rack (SynthEdit(..))
import Triggerfish.Geode.Rack as Rack
import Triggerfish.Geode.ModPanel as ModPanel
import Triggerfish.Geode.Synth (Synth)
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
  -- a kit's chosen pad, by kit
  , pads :: Object.Object Int
  -- how long a note from the keyboard holds, ms; and its octave
  , gateMs :: Number
  , octave :: Int
  -- the synth beeping its C on the beat, to hear an edit as it is made; and
  -- a count that ends a beeping loop when it moves on
  , beeping :: Maybe String
  , beepRun :: Int
  -- the tempo the pages share, for the beeping
  , bpm :: Number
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
  | ChoosePad String Int
  | Route RM.Source String Boolean
  | Play String Int
  | SetGate Number
  | Octave Int
  | Beep String
  | KeyDown KE.KeyboardEvent

component :: forall q i o m. MonadAff m => H.Component q i o m
component = H.mkComponent
  { initialState: \_ -> { tab: Synths, synths: [], panels: Object.empty, table: [], current: Nothing, pads: Object.empty, gateMs: 400.0, octave: 4, beeping: Nothing, beepRun: 0, bpm: 120.0 }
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
    liftEffect $ RStore.onChange (HS.notify listener RoutingStored)
    liftEffect $ Tempo.onChange (HS.notify listener TempoStored)
    win <- liftEffect window
    void $ H.subscribe $ eventListener KET.keydown (Window.toEventTarget win) (map KeyDown <<< KE.fromEvent)
    panels <- liftAff (attempt GeodePanels.load)
    for_ panels \ps -> H.modify_ _ { panels = ps }
    hash <- liftEffect Route.readHash
    handleAction (FromHash hash)
    liftEffect $ Route.onHashChange (HS.notify listener <<< FromHash)

  SynthsStored -> do
    xs <- liftEffect Synth.load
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

  -- `#mica` opens on Mica's chamber, on whichever tab holds it
  FromHash h -> do
    st <- H.get
    for_ (Synth.find h st.synths) \s -> do
      H.modify_ _ { tab = if isKit s.firmware then Kits else Synths }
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

  EditSynth e -> do
    st <- H.get
    let synths = Rack.applyEdit e st.synths
    liftEffect do
      Synth.save synths
      Geode.refresh
    H.modify_ _ { synths = synths }
    case e of
      AddSynth f -> do
        let name = Rack.newName f st.synths
        H.modify_ _ { tab = if isKit f then Kits else Synths }
        handleAction (Jump name)
      _ -> pure unit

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
    liftEffect (Geode.play name { note, velocity: 100, delayMs: 0.0, durMs: st.gateMs })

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

beepLoop :: forall o m. MonadAff m => String -> Int -> H.HalogenM State Action () o m Unit
beepLoop name run = do
  st <- H.get
  when (st.beepRun == run) do
    let
      beatMs = 60000.0 / st.bpm
      beats = max 1.0 (Number.ceil ((st.gateMs + 100.0) / beatMs))
    liftEffect (Geode.play name { note: 12 * (st.octave + 1), velocity: 100, delayMs: 0.0, durMs: st.gateMs })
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
                 , Rack.newSheet { onEdit: EditSynth, onClose: Nothing, jacks: false } st.synths ] ] )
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
chamber st s =
  let beeping = st.beeping == Just s.name in
  HH.section
    [ cls ("chamber" <> (if st.current == Just s.name then " current" else ""))
    , HP.id (chamberId s.name)
    , HE.onMouseDown \_ -> Focus s.name
    ]
    [ HH.h2 [ cls "name" ] [ HH.text s.name, HH.small_ [ HH.text (firmwareLabel s.firmware) ] ]
    , if isKit s.firmware then HH.text "" else HH.div [ cls "beepbar" ]
        [ HH.button
            [ cls (if beeping then "beep on" else "beep"), HE.onClick \_ -> Beep s.name
            , HP.title "beep the keyboard's C on the beat, to hear each edit as you make it (space bar)" ]
            [ HH.text (if beeping then "■ beeping C" <> show (st.octave - 1) else "▶ beep C" <> show (st.octave - 1)) ]
        ]
    , voices st s
    , keyboard st s
    -- a synth's LFOs and envelopes; a kit has none (AC, 2026-12-12)
    , if isKit s.firmware then HH.text "" else ModPanel.view EditSynth s
    , Rack.sheet { onEdit: EditSynth, onClose: Nothing, jacks: true } (ChoosePad s.name) (fromMaybe 1 (Object.lookup s.name st.pads)) st.panels s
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
         , HP.title ((if on then "stop sending " else "send ") <> label src <> (if on then " to " else " to ") <> s.name)
         , HE.onClick \_ -> Route src s.name (not on) ]
         [ HH.text (short src) ]
  label = case _ of
    RM.SDrumLane i -> show (i + 1) <> " " <> P.laneName i
    src -> RM.sourceLabel src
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
