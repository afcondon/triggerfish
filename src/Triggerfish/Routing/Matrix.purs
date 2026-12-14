-- | **The router's matrix** (docs/kb/plans/matrix-router.md): the routing
-- | table drawn AUM-style, as one grid (AC, 2026-12-12; it was three: notes,
-- | drums and Continuo). Rows are grouped by machine, in the flow chart's
-- | order; columns by kind of destination; each group folds to one row or
-- | column that counts what it holds. A cell no source of its row can use is
-- | drawn, hatched, so the columns line up for every machine.
-- |
-- | What a column shares is said once, in its head (a port, the FH-2's gates);
-- | a cell carries only what varies (a channel, a jack, an envelope); the row
-- | says whose. So nothing is printed sixteen times. A drum MIDI column whose
-- | legs all share a channel names it in the head, and its cells are dots.
-- |
-- | Every change is one of the router's own edits (`Routing.Edit`), so the
-- | matrix and the ledger change the table the same way. An empty cell adds a
-- | leg with sensible defaults; a filled one opens its details under the grid
-- | (step the value, trim, on/off, remove).
-- |
-- | A destination with settings of its own has a **sheet**, opened from its
-- | column head, as tapping a node in AUM opens it: a Rample's slicing and each
-- | voice's trigger; each sample voice's set and window; and, for a drum MIDI
-- | port, the note each lane sends (Drum Rack pads, GM, or one per lane). The grid says where;
-- | the sheet says what the thing at the end of the wire is set to.
module Triggerfish.Routing.Matrix
  ( Pick
  , Env
  , view
  , columnOf
  , revealing
  ) where

import Prelude

import Triggerfish.Geode.Firmware (firmwareLabel, firmwareModule)
import Triggerfish.Geode.Panels (Panels)
import Triggerfish.Geode.Rack (SynthEdit)
import Triggerfish.Geode.Rack as Rack
import Triggerfish.Geode.Synth (Synth)
import Triggerfish.Geode.Synth as Synth

import Data.Array (concatMap, filter, find, length, mapMaybe, mapWithIndex, nub, null, snoc)
import Data.Array as Array
import Data.Foldable (maximum, minimum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as Number
import Data.String (Pattern(..), contains)
import Foreign.Object (Object)
import Foreign.Object as Object
import Data.String as Str
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reef.Balistes.Pattern as P
import Triggerfish.Continuo as Continuo
import Triggerfish.Routing.Edit (Edit(..))
import Triggerfish.Routing.Model as RM
import Triggerfish.SampleSets (SampleSet)

-- | A cell picked for its details: whose, and which column.
type Pick = { source :: RM.Source, col :: String }

type Env i =
  { table :: RM.Table
  , ports :: Array String
  -- what Continuo is hosting, as it says; none when it does not answer
  , continuo :: Array Continuo.Layer
  -- the output device Continuo is playing to
  , continuoOutput :: Continuo.Output
  -- Vetula's cards' channels: each card is a row (`RM.cardSource`), routed
  -- like a head; its address, the channel, is set in its line
  , cards :: Array Int
  , sampleSets :: Array SampleSet
  , pick :: Maybe Pick
  , focus :: Maybe String -- a column to light, when opened from the chart
  , sheet :: Maybe String -- a column whose settings sheet is open
  , fold :: Boolean -- drum lanes routed alike shown as one row
  -- the machines and column groups folded by hand (`Routing.Folds`)
  , folds :: Object Boolean
  , onFolds :: Array { key :: String, folded :: Boolean } -> i
  , onEdits :: Array Edit -> i
  , onPick :: Maybe Pick -> i
  , onSheet :: Maybe String -> i
  , onAudition :: RM.Destination -> i
  -- an instrument in Continuo (1 is the first) and its new level or pan
  , onMix :: Int -> Continuo.Mix -> i
  -- every note off in Continuo
  , onPanic :: i
  -- the browser's own voice, as Vetula.Voice names it, and the next one
  , browserVoice :: { label :: String, title :: String }
  -- this browser's Geode synths, a column each, and a sheet each: the
  -- firmwares' params (from /geode/firmwares.js), and what changes a synth
  , synths :: Array Synth
  , geodePanels :: Panels
  , onSynth :: SynthEdit -> i
  , onCycleVoice :: i
  , onFold :: Boolean -> i
  , onClose :: i
  }

-- ---------------------------------------------------------------------------
-- Columns
-- ---------------------------------------------------------------------------

type Col =
  { key :: String
  , group :: String
  , name :: String
  , sub :: String
  , fam :: String
  , missing :: Boolean
  -- the kind `Routing.Edit.AddLeg` adds for this column, and its port
  , addKind :: Maybe String
  , port :: Maybe String
  -- the value a new leg here starts with, when the column fixes it: an
  -- instrument in Continuo is a channel
  , start :: Maybe Int
  }

-- | The port a leg names, as the port that exists (a table may hold a needle,
-- | "IAC", for "IAC Driver Tidal"); the needle itself when none matches.
portOf :: Array String -> String -> String
portOf ports needle = fromMaybe needle (find (contains (Pattern needle)) ports)

-- | The column a destination belongs to. A Continuo leg belongs to the
-- | instrument on its channel when every instrument has a channel of its own
-- | (`Continuo.split`), and to the column of legs nothing plays when no
-- | instrument is on that channel. Otherwise Continuo is one column and the
-- | channel is the cell's value, as it always was.
columnOf :: Array Continuo.Layer -> Array String -> RM.Destination -> String
columnOf hosted ports = case _ of
  RM.DMidi d -> "midi:" <> portOf ports d.port
  RM.DContinuo d
    | not (Continuo.split hosted) -> "continuo"
    | d.channel `Array.elem` Continuo.channels hosted -> "continuo:" <> show d.channel
    | otherwise -> continuoUnheard
  RM.DFh2Env _ -> "fh2env"
  RM.DFh2Gate _ -> "fh2gate"
  RM.DEs9Cv _ -> "es9cv"
  RM.DFh2Voice _ -> "fh2voice"
  RM.DEs9Gate _ -> "es9gate"
  RM.DRample d -> "rample:" <> portOf ports d.port
  RM.DRamplePoly d -> "rample:" <> portOf ports d.port
  RM.DPoly d -> "poly:" <> RM.instrumentLabel d.inst
  RM.DSample _ -> "sample"
  RM.DGeode d -> "geode:" <> d.synth

-- | The browser voice's column: the fallback, not a route (`voiceCell`).
voiceKey :: String
voiceKey = "browser-voice"

-- | The column that adds a Geode synth: a sheet, not a destination.
newSynthKey :: String
newSynthKey = "geode-new"

-- | The column of Continuo legs on a channel no instrument listens on.
continuoUnheard :: String
continuoUnheard = "continuo:unheard"

-- | Whether a column is one instrument in Continuo, where a leg is a tick.
isInstrument :: String -> Boolean
isInstrument key = Str.take 9 key == "continuo:" && key /= continuoUnheard

isContinuoKey :: String -> Boolean
isContinuoKey key = Str.take 8 key == "continuo"

-- | The field a cell's value steps, and the value.
valueOf :: RM.Destination -> Maybe { field :: String, value :: Int }
valueOf = case _ of
  RM.DMidi d -> Just { field: "channel", value: d.channel }
  RM.DContinuo d -> Just { field: "channel", value: d.channel }
  RM.DFh2Env d -> Just { field: "slot", value: d.slot }
  RM.DFh2Gate d -> Just { field: "jack", value: d.jack }
  RM.DEs9Cv d -> Just { field: "jack", value: d.jack }
  RM.DFh2Voice d -> Just { field: "channel", value: d.channel }
  RM.DEs9Gate d -> Just { field: "jack", value: d.jack }
  RM.DRample d -> Just { field: "voice", value: d.voice }
  _ -> Nothing

isDrum :: RM.Source -> Boolean
isDrum = case _ of
  RM.SDrumLane _ -> true
  _ -> false

-- ---------------------------------------------------------------------------
-- Machines: the rows' groups
-- ---------------------------------------------------------------------------

-- | A machine and its rows, in the flow chart's order (AC, 2026-12-12).
type Machine = { key :: String, name :: String, noun :: String, sources :: Array RM.Source }

machinesOf :: forall i. Env i -> Array Machine
machinesOf env = filter (not <<< null <<< _.sources)
  [ { key: "odonus", name: "Odonus", noun: "heads", sources: map RM.SOdonusHead (Array.range 0 3) }
  , { key: "vetula", name: "Vetula", noun: "cards", sources: map RM.cardSource env.cards }
  , { key: "balistes", name: "Balistes", noun: "lanes", sources: map RM.SDrumLane (Array.range 0 15) }
  , { key: "selene", name: "Selene", noun: "banks", sources: Array.nubEq (filter isSelene (map _.source env.table)) }
  ]
  where
  isSelene = case _ of
    RM.SSeleneBank _ -> true
    _ -> false

-- | The fold keys a chart link opens, so the column it lights is shown: its
-- | machine's rows (Limulus's lanes are Balistes's) and the column's group.
revealing :: String -> Maybe String -> Array String
revealing machine focus =
  [ rowFold (if machine == "limulus" then "balistes" else machine) ] <> maybe [] (\k -> [ colFold (groupOfKey k) ]) focus

rowFold :: String -> String
rowFold m = "row:" <> m

colFold :: String -> String
colFold g = "col:" <> g

-- | The group a column is drawn in, by its key.
groupOfKey :: String -> String
groupOfKey key = case Str.takeWhile (_ /= Str.codePointFromChar ':') key of
  "midi" -> "MIDI ports"
  "continuo" -> "Hosted"
  "continuo-all" -> "Hosted"
  "geode" -> "Browser"
  "browser-voice" -> "Browser"
  "geode-new" -> "Browser"
  "rample" -> "Samplers"
  "sample" -> "Samplers"
  "fh2env" -> "Modular"
  "fh2gate" -> "Modular"
  "fh2voice" -> "Modular"
  "es9cv" -> "Modular"
  "es9gate" -> "Modular"
  "poly" -> "Modular"
  _ -> "Other"

-- ---------------------------------------------------------------------------
-- Columns
-- ---------------------------------------------------------------------------

-- | Every column: every port that exists, every fixed rig destination, and
-- | any destination a leg names that is not among them (drawn as missing when
-- | its port is absent).
columns :: forall i. Env i -> Array Col
columns env = Array.sortWith (\c -> fromMaybe 9 (Array.elemIndex c.group groupOrder)) (fixed <> extra)
  where
  midi p = { key: "midi:" <> p, group: "MIDI ports", name: if p == "" then "no port chosen" else p, sub: if p `Array.elem` env.ports then "" else "not on this computer"
           , fam: "midi", missing: not (p `Array.elem` env.ports), addKind: Just "midi", port: Just p, start: Nothing }
  one key group name sub fam addKind = { key, group, name, sub, fam, missing: false, addKind, port: Nothing, start: Nothing }
  -- Continuo: a column for each instrument it hosts, when each has a channel
  -- of its own; one column, the channel in the cell, when it does not.
  continuoCols
    | Continuo.split env.continuo = Continuo.channels env.continuo <#> \ch ->
        (one ("continuo:" <> show ch) "Hosted" (Continuo.instrumentOn env.continuo ch) "Continuo" "continuo" (Just "continuo")) { start = Just ch }
    | otherwise = [ one "continuo" "Hosted" "Continuo" "piano" "continuo" (Just "continuo") ]
  rampleCols = map (\p -> { key: "rample:" <> p, group: "Samplers", name: p, sub: (if contains (Pattern "Rample") p then "" else "Rample"), fam: "rample", missing: not (p `Array.elem` env.ports), addKind: Just "rample-1", port: Just p, start: Nothing })
                 (filter (contains (Pattern "Rample")) env.ports)
  -- A port with a column of its own kind (the FH-2's envelopes and gates,
  -- Continuo, a Rample) is not offered again as a plain MIDI port; a leg that
  -- does name it plainly still gets its column, among the extras.
  plain p = not (Array.any (\k -> contains (Pattern k) (Str.toLower p)) [ "rample", "fh-2", "continuo" ])
  fixed = map midi (filter plain env.ports) <> continuoCols <> geodeCols <>
    [ one "fh2env" "Modular" "FH-2 envelopes" "" "cv" (Just "fh2env")
    , one "es9cv" "Modular" "ES-9 CV" "calibrated" "cv" (Just "es9cv")
    , one "fh2voice" "Modular" "FH-2 voices" "by channel" "cv" (Just "fh2voice")
    , one "fh2gate" "Modular" "FH-2 gates" "QuadDrum" "cv" (Just "fh2gate")
    ] <> rampleCols <> [ one "sample" "Samplers" "Sample voices" "SuperDirt" "sample" (Just "sample") ]
  -- the Geode synths, played by the page itself (Triggerfish.Geode)
  geodeCols = [ one voiceKey "Browser" "Browser voice" env.browserVoice.label "geode" Nothing ] <> (env.synths <#> \s ->
    one ("geode:" <> s.name) "Browser" s.name (firmwareLabel s.firmware <> " · " <> firmwareModule s.firmware) "geode" (Just ("geode-" <> s.name)))
    <> [ one newSynthKey "Browser" "+ synth" "Geode" "geode" Nothing ]
  known = map _.key fixed
  used = nub (concatMap (\src -> map (columnOf env.continuo env.ports <<< _.dest) (legsOf env src)) (allSources env))
  extra = mapMaybe extraCol (filter (\k -> not (k `Array.elem` known)) used)
  extraCol k = case Array.uncons (splitKey k) of
    Just { head: "midi", tail: [ p ] } -> Just (midi p)
    Just { head: "rample", tail: [ p ] } -> Just { key: k, group: "Samplers", name: p, sub: (if contains (Pattern "Rample") p then "" else "Rample"), fam: "rample", missing: not (p `Array.elem` env.ports), addKind: Just "rample-1", port: Just p, start: Nothing }
    Just { head: "poly", tail: [ i ] } -> Just (one k "Modular" i "poly" "cv" Nothing)
    -- a leg to a synth this browser no longer has: shown, so it can be
    -- seen and stopped
    Just { head: "geode", tail: [ n ] } -> Just ((one k "Browser" n "no such synth" "geode" Nothing) { missing = true })
    Just { head: "es9gate" } -> Just (one k "Modular" "ES-9 gates" "" "cv" Nothing)
    -- legs on a channel no instrument listens on: shown, so they can be
    -- seen and stopped, and not offered
    Just { head: "continuo" } | k == continuoUnheard -> Just ((one k "Hosted" "Continuo" "no instrument" "continuo" Nothing) { missing = true })
    Just { head: "continuo" } -> Just (one k "Hosted" "Continuo" "piano" "continuo" Nothing)
    _ -> Just (one k "Other" k "" "midi" Nothing)
  splitKey k = case Str.indexOf (Pattern ":") k of
    Just i -> [ Str.take i k, Str.drop (i + 1) k ]
    Nothing -> [ k ]

groupOrder :: Array String
groupOrder = [ "MIDI ports", "Hosted", "Browser", "Modular", "Samplers", "Other" ]

-- | Whether a source can be sent to a column. The rule the two grids made by
-- | which columns each drew (AC, 2026-12-12: kept as it was, to be widened
-- | on its own), less one wall: a drum lane can reach Continuo, which plays
-- | it on the lane's pad, as the model always could.
accepts :: RM.Source -> Col -> Boolean
accepts src c
  | c.key == newSynthKey = false
  | c.key == voiceKey = case src of
      RM.SOdonusHead _ -> true
      _ -> false
  | c.key `Array.elem` [ "fh2env", "es9cv", "fh2voice" ] = not (isDrum src)
  | c.key `Array.elem` [ "fh2gate", "sample" ] = isDrum src
  | otherwise = true

-- ---------------------------------------------------------------------------
-- Cells
-- ---------------------------------------------------------------------------

allSources :: forall i. Env i -> Array RM.Source
allSources env = concatMap _.sources (machinesOf env)

-- | A source's legs. A card with no row yet plays its default, so show that.
legsOf :: forall i. Env i -> RM.Source -> Array RM.Leg
legsOf env src = case RM.cardChannelOf src of
  Just ch -> RM.cardLegs env.ports env.table ch
  Nothing -> RM.legsFor env.table src

-- | The legs of a source in a column, with their index among the source's legs.
legsIn :: forall i. Env i -> RM.Source -> String -> Array { i :: Int, leg :: RM.Leg }
legsIn env src key =
  filter (\x -> columnOf env.continuo env.ports x.leg.dest == key) (mapWithIndex (\i leg -> { i, leg }) (legsOf env src))

-- | Whether a source sounds through a column: a leg there, or for the
-- | browser voice, falling back to it.
reaches :: forall i. Env i -> RM.Source -> String -> Boolean
reaches env src key
  | key == voiceKey = case src of
      RM.SOdonusHead _ -> RM.fallsToBrowser env.ports env.table src
      _ -> false
  | otherwise = not (null (legsIn env src key))

-- | A MIDI column's shared drum channel, when every lane's leg in it has the
-- | same one.
sharedChannel :: forall i. Env i -> String -> Maybe Int
sharedChannel env key =
  case nub (concatMap (\src -> mapMaybe (\x -> _.value <$> valueOf x.leg.dest) (legsIn env src key)) lanes) of
    [ ch ] -> Just ch
    _ -> Nothing
  where
  lanes = map RM.SDrumLane (Array.range 0 15)

-- | The edits that add a leg for this source in this column, with a starting
-- | value: a head on its own channel and envelope, a drum lane on channel 10.
-- | `n` is the index the new leg will have: the source's leg count.
addEdits :: RM.Source -> Col -> Int -> Array Edit
addEdits src col n = case col.addKind of
  Nothing -> []
  Just kind ->
    [ AddLeg src kind ]
      <> maybe [] (\p -> [ SetPort src n p ]) col.port
      <> case kind of
           "midi" -> [ SetField src n "channel" (show start) ]
           "continuo" -> [ SetField src n "channel" (show (fromMaybe start col.start)) ]
           "fh2env" -> [ SetField src n "slot" (show own) ]
           _ -> []
  where
  start = if isDrum src then 10 else own
  own = case src of
    RM.SOdonusHead h -> h + 1
    other -> fromMaybe 1 (RM.cardChannelOf other)

-- | What the grid draws across: a column, or a group of them folded to one.
data Slot
  = Open Col
  | Shut { name :: String, cols :: Array Col }

-- | What the grid draws down: one row (or drum lanes routed alike, as one),
-- | or a machine folded to one.
data Band
  = Rows Machine (Array (Array RM.Source))
  | Folded Machine

-- | The routing grid, as the Dashboard's routing view: every machine's rows
-- | against every destination, each machine and each group of columns
-- | foldable (AC, 2026-12-12: one grid, so nothing has to be looked for on
-- | another page).
view :: forall w i. Env i -> HH.HTML w i
view env =
  HH.div [ cls "matrix-card page" ]
    [ HH.div [ cls "matrix-scroll" ] [ table ]
    , details
    ]
  where
  cols = columns env
  srcs = allSources env
  machines = machinesOf env
  -- a group never folded or unfolded by hand is open when anything is
  -- routed through it
  folded key default = fromMaybe default (Object.lookup key env.folds)
  groups = Array.foldl (\acc c -> case Array.unsnoc acc of
                           Just { init, last } | last.name == c.group -> snoc init last { cols = snoc last.cols c }
                           _ -> snoc acc { name: c.group, cols: [ c ] }) [] cols
  groupShut g = folded (colFold g.name) (not (Array.any (\src -> Array.any (reaches env src <<< _.key) g.cols) srcs))
  machineShut m = folded (rowFold m.key) (not (Array.any (\src -> Array.any (reaches env src <<< _.key) cols) m.sources))
  slots = groups # concatMap \g -> if groupShut g then [ Shut g ] else map Open g.cols
  bands = machines <#> \m -> if machineShut m then Folded m else Rows m (rowsOf m)
  -- rows: one source each, or with folding, every drum lane routed exactly
  -- alike (same legs in every column) as one row, where the first of them stood
  rowsOf m
    | m.key == "balistes" && env.fold =
        Array.foldl (\acc src -> case Array.findIndex (\g -> maybe false (\h -> sig h == sig src) (Array.head g)) acc of
                       Just k -> fromMaybe acc (Array.modifyAt k (_ `snoc` src) acc)
                       Nothing -> snoc acc [ src ]) [] m.sources
    | otherwise = map pure m.sources
  sig src = map (\c -> map (\x -> { dest: x.leg.dest, on: x.leg.on, offsetMs: x.leg.offsetMs }) (legsIn env src c.key)) cols
  -- the chart opens the grid on "continuo": light every instrument's column
  focused c = env.focus == Just c.key || (env.focus == Just "continuo" && isContinuoKey c.key)
  fold key b = env.onFolds [ { key, folded: b } ]
  table =
    HH.table [ cls "m" ]
      [ HH.thead_
          [ HH.tr_ ([ HH.th [ HP.colSpan 2 ] [] ] <> map groupHead groups)
          , HH.tr_ ([ HH.th [ HP.colSpan 2 ] [] ] <> map slotHead slots)
          ]
      , HH.tbody_ (concatMap band bands)
      ]
  groupHead g
    | groupShut g =
        HH.th [ cls "group shut", HP.title (g.name <> ": " <> columnsText (length g.cols) <> ", folded · click to open") ]
          [ HH.button [ cls "fold", HE.onClick \_ -> fold (colFold g.name) false ] [ HH.text ("\x25B8 " <> g.name) ] ]
    | otherwise =
        HH.th [ cls "group", HP.colSpan (length g.cols) ]
          [ HH.button [ cls "fold", HP.title ("fold " <> g.name <> " to one column"), HE.onClick \_ -> fold (colFold g.name) true ] [ HH.text ("\x25BE " <> g.name) ] ]
  slotHead = case _ of
    Open c -> colHead c
    Shut g ->
      HH.th [ cls "col shut", HP.title (Str.joinWith ", " (map _.name g.cols)) ]
        [ HH.span [ cls "lab" ] [ HH.b_ [ HH.text (show (length g.cols)) ], HH.small_ [ HH.text (if length g.cols == 1 then "column" else "columns") ] ] ]
  band = case _ of
    Folded m ->
      [ HH.tr [ cls "machine-row shut" ]
          ([ HH.th [ cls "machine" ]
               [ HH.button [ cls "fold", HP.title ("open " <> m.name <> "'s " <> m.noun), HE.onClick \_ -> fold (rowFold m.key) false ] [ HH.text ("\x25B8 " <> m.name) ] ]
           , HH.th [ cls "row" ] [ HH.text (show (length m.sources) <> " " <> m.noun) ]
           ] <> map (machineCell m) slots) ]
    Rows m rows ->
      mapWithIndex (\k group ->
        HH.tr [ cls ((if maybe false (\pk -> Array.elem pk.source group) env.pick then "picked" else "") <> (if length group > 1 then " folded" else "") <> (if k == 0 then " first" else "")) ]
          ((if k == 0 then
              [ HH.th [ cls "machine", HP.rowSpan (length rows) ]
                  [ HH.button [ cls "fold", HP.title ("fold " <> m.name <> " to one row"), HE.onClick \_ -> fold (rowFold m.key) true ] [ HH.text ("\x25BE " <> m.name) ] ] ]
            else [])
           <> [ HH.th [ cls "row" ] (rowLabel group) ] <> map (slotCell group) slots)) rows
  rowLabel group = case group of
    [ RM.SDrumLane i ] -> [ HH.text (laneLabel i) ]
    [ src ] -> [ HH.text (RM.sourceLabel src) ]
    _ -> [ HH.text (Str.joinWith " · " (map whose group)) ]
  slotCell group = case _ of
    Open c -> cell group c
    Shut g -> shutCell group g
  -- a row against a folded group: how many of its columns the row reaches
  shutCell group g =
    let
      src = fromMaybe (RM.SDrumLane 0) (Array.head group)
      open = fold (colFold g.name) false
      n = length (filter (reaches env src <<< _.key) g.cols)
    in
      if not (Array.any (accepts src) g.cols) then inert (whose src <> " cannot go to " <> g.name)
      else summary open (if n == 0 then "" else show n)
        (whose src <> (if n == 0 then " goes nowhere in " else " reaches " <> show n <> " of " <> show (length g.cols) <> " in ") <> g.name <> " · click to open")
  -- a folded machine against a column, or a folded group: how many of its
  -- rows reach it
  machineCell m slot =
    let
      within = case slot of
        Open c -> [ c ]
        Shut g -> g.cols
      name = case slot of
        Open c -> c.name
        Shut g -> g.name
      opens = [ { key: rowFold m.key, folded: false } ] <> case slot of
        Shut g -> [ { key: colFold g.name, folded: false } ]
        Open _ -> []
      able = filter (\src -> Array.any (accepts src) within) m.sources
      n = length (filter (\src -> Array.any (reaches env src <<< _.key) within) m.sources)
    in
      if null able then inert (m.name <> " cannot go to " <> name)
      else summary (env.onFolds opens) (if n == 0 then "" else show n <> "/" <> show (length m.sources))
        (show n <> " of " <> m.name <> "'s " <> show (length m.sources) <> " " <> m.noun <> " reach " <> name <> " · click to open")
  summary act text title =
    HH.td [ cls ("sum" <> (if text == "" then "" else " filled")) ]
      [ HH.div [ cls "hit", HP.title title, HE.onClick \_ -> act ] [ HH.span [ cls "count" ] [ HH.text text ] ] ]
  inert title = HH.td [ cls "inert", HP.title title ] []
  colHead c =
    HH.th ([ cls ("col" <> (if c.missing then " missing" else "") <> (if focused c || sheetIs c.key then " focus" else "") <> (if hasSheet c.key then " has-sheet" else ""))
           , HP.title (if c.key == voiceKey then "the voice a head plays when nothing else reaches it: " <> env.browserVoice.title <> " \x00b7 click for the next voice" else if c.key == continuoUnheard then "sent to Continuo on a channel no instrument listens on: silent" else if isContinuoKey c.key then c.name <> ": open Continuo's mixer" else if c.missing then c.name <> " is not on this computer" else if hasSheet c.key then c.name <> ": open its settings" else c.name) ]
           <> (if c.key == voiceKey then [ HE.onClick \_ -> env.onCycleVoice ]
               else if hasSheet c.key then [ HE.onClick \_ -> env.onSheet (if sheetIs c.key then Nothing else Just c.key) ] else []))
      [ HH.span [ cls "lab" ]
          [ HH.b_ [ HH.text c.name ]
          , HH.small_ [ HH.text (headSub c) ]
          ]
      , HH.span [ cls ("fam " <> c.fam) ] []
      ]
  -- a MIDI column the drum lanes reach says their channel and notes
  headSub c
    | isMidiKey c.key && laneLegs c.key = case sharedChannel env c.key of
        Just ch -> joinSub c.sub ("drums ch " <> show ch <> " · " <> noteMapName c.key)
        Nothing -> joinSub c.sub ("drums · " <> noteMapName c.key)
    | otherwise = c.sub
  laneLegs key = Array.any (\src -> isDrum src && not (null (legsIn env src key))) srcs
  -- what a drum MIDI column's lanes send, as one word when they agree on one
  noteMapName key =
    let ls = concatMap (\src -> map (\x -> { src, leg: x.leg }) (legsIn env src key)) (filter isDrum srcs)
    in if Array.all (\x -> isPad x.src x.leg) ls then "pads"
       else if Array.all (\x -> x.leg.note < 0) ls then "GM"
       else "custom notes"
  isPad src leg = case src of
    RM.SDrumLane i -> leg.note == RM.drumPad i
    _ -> false
  joinSub a b = if a == "" then b else a <> " · " <> b
  cell group c
    | c.key == voiceKey = voiceCell group
    | c.key == newSynthKey = HH.td [ cls "cell" ] []
    | not (accepts (fromMaybe (RM.SDrumLane 0) (Array.head group)) c) =
        inert (maybe "" whose (Array.head group) <> " cannot go to " <> c.name)
    | otherwise = routeCell group c
  -- The browser voice's column: not a route but the fallback, shown so it can
  -- be seen and stopped. A ghost where a head will fall back (its ✕ keeps the
  -- head silent instead), "silent" where it has been told not to (a click
  -- restores the fallback), nothing where a route reaches.
  voiceCell group =
    let
      src = fromMaybe (RM.SDrumLane 0) (Array.head group)
      falls = RM.fallsToBrowser env.ports env.table src
      silenced = not (RM.fallsBackFor env.table src) && not (Array.any (RM.reachesInSolo env.ports) (RM.legsFor env.table src))
    in case src of
      RM.SOdonusHead _
        | falls ->
            HH.td [ cls "filled" ]
              [ HH.div [ cls "hit", HP.title (whose src <> " plays the browser voice (" <> env.browserVoice.label <> "): nothing else reaches it") ]
                  [ HH.span [ cls "dot geode ghost" ] [] ]
              , HH.button
                  [ cls "unroute", HP.title ("keep " <> whose src <> " silent instead")
                  , HE.onClick \_ -> env.onEdits (map (\s -> SetFallsBack s false) group) ]
                  [ HH.text "\x00d7" ]
              ]
        | silenced ->
            HH.td []
              [ HH.div
                  [ cls "hit", HP.title (whose src <> " is silent: nothing reaches it, and it does not play the browser voice \x00b7 click to play it")
                  , HE.onClick \_ -> env.onEdits (map (\s -> SetFallsBack s true) group) ]
                  [ HH.span [ cls "silenced" ] [ HH.text "silent" ] ]
              ]
      RM.SOdonusHead _ ->
        HH.td [] [ HH.div [ cls "hit", HP.title (whose src <> " reaches its routes, so the browser voice is not needed") ] [] ]
      _ -> inert "only Odonus heads fall back to the browser voice"
  routeCell group c =
    let
      src = fromMaybe (RM.SDrumLane 0) (Array.head group)
      here = legsIn env src c.key
      picked = maybe false (\pk -> pk.col == c.key && Array.elem pk.source group) env.pick
      shared = if isDrum src then sharedChannel env c.key else Nothing
      mark x =
        let off = if x.leg.on then "" else " off"
        in case valueOf x.leg.dest of
             -- a drum lane's MIDI leg: the note it sends, which is the pad it plays
             Just v | isDrum src && isMidi x.leg.dest ->
               HH.span [ cls ("v " <> c.fam <> off), HP.title (noteTitle src x.leg <> (if shared == Just v.value then "" else " · ch " <> show v.value)) ]
                 [ HH.text (foldedNotes x) ]
             -- an instrument in Continuo: the column says which, so a leg is a tick
             Just _ | isInstrument c.key -> HH.span [ cls ("dot " <> c.fam <> off) ] []
             Just v | not (isMidi x.leg.dest && shared == Just v.value) -> HH.span [ cls ("v " <> c.fam <> off) ] [ HH.text (show v.value) ]
             _ -> HH.span [ cls ("dot " <> c.fam <> off) ] []
      -- a folded row's lanes play their own pads: say the run they cover
      foldedNotes x =
        let ns = concatMap (\s -> map (sentNote s <<< _.leg) (legsIn env s c.key)) group
        in case minimum ns, maximum ns of
             Just lo, Just hi | lo /= hi -> show lo <> "–" <> show hi
             _, _ -> show (sentNote src x.leg)
    in
      -- One click either way (AC, 2026-10-29: adding took one click and
      -- removing two, "reminiscent of dark patterns"): an empty cell sends
      -- there, a filled one's ✕ stops it, and the cell itself opens its
      -- details. The ✕ is the cell's sibling, not its child, so the cell's
      -- own click never fires with it.
      HH.td
        [ cls ((if picked then "picked" else "") <> (if focused c then " focus" else "") <> (if null here then "" else " filled")) ]
        ( [ HH.div
              [ cls "hit"
              , HP.title (whose src <> " → " <> c.name)
              , HE.onClick \_ ->
                  if not (null here) then env.onPick (if picked then Nothing else Just { source: src, col: c.key })
                  else case concatMap (\s -> addEdits s c (length (legsOf env s))) group of
                    [] -> env.onPick Nothing
                    es -> env.onEdits es
              ]
              (map mark here) ]
            <> (if null here then [] else
                  [ HH.button
                      [ cls "unroute", HP.title ("stop sending " <> whose src <> " to " <> c.name)
                      , HE.onClick \_ -> env.onEdits (removals group c.key) ]
                      [ HH.text "\x00d7" ] ]) )
  -- every leg of the row (or folded rows) in that column, the highest index
  -- first so the ones before it keep theirs
  removals group key = group # concatMap \s ->
    map (\x -> RemoveLeg s x.i) (Array.reverse (Array.sortWith _.i (legsIn env s key)))
  details = case env.sheet of
    -- any of Continuo's columns opens its mixer: every instrument, side by side
    Just key
      | isContinuoKey key ->
          HH.div [ cls "matrix-sheet" ]
            [ HH.div [ cls "who" ]
                [ HH.text "Continuo"
                , HH.button [ cls "sheet-close", HE.onClick \_ -> env.onSheet Nothing ] [ HH.text "done" ]
                ]
            , mixer
            ]
      | key == newSynthKey -> Rack.newSheet { onEdit: env.onSynth, onClose: Just (env.onSheet Nothing), jacks: false, part: Nothing } env.synths
      | Just s <- synthOf key ->
          Rack.sheet { onEdit: env.onSynth, onClose: Just (env.onSheet Nothing), jacks: false, part: Nothing }
            (\n -> env.onSheet (Just ("geode:" <> s.name <> "@" <> show n))) (kitPadOf key) env.geodePanels s
    Just key -> sheet key
    Nothing -> pickDetails
  pickDetails = case env.pick of
    Nothing -> HH.p [ cls "matrix-hint" ] [ HH.text "Click an empty cell to send there, its × to stop, the cell for its details. A Rample's slicing and a sample's window are set in the router on Triggerfish's and Balistes's own pages." ]
    Just pk ->
      let here = legsIn env pk.source pk.col
      in HH.div [ cls "matrix-details" ]
           ([ HH.div [ cls "who" ] [ HH.text (whose pk.source <> " → " <> maybe pk.col _.name (find (\c -> c.key == pk.col) cols)) ] ]
             <> map (legDetail pk.source) here
             <> (if isInstrument pk.col then [] else [ HH.button [ cls "add", HE.onClick \_ -> maybe (env.onPick Nothing) (\c -> env.onEdits (addEdits pk.source c (length (legsOf env pk.source)))) (find (\c -> c.key == pk.col) cols) ] [ HH.text "+ another" ] ]))
  legDetail src x =
    HH.div [ cls ("leg" <> if x.leg.on then "" else " off") ]
      ( ( if isDrum src && isMidi x.leg.dest then
            [ HH.span [ cls "field" ] [ HH.text "note" ]
            , HH.button [ HE.onClick \_ -> env.onEdits [ SetNote src x.i (show (sentNote src x.leg - 1)) ] ] [ HH.text "−" ]
            , HH.span [ cls "val", HP.title (noteTitle src x.leg) ] [ HH.text (show (sentNote src x.leg) <> " " <> noteName (sentNote src x.leg)) ]
            , HH.button [ HE.onClick \_ -> env.onEdits [ SetNote src x.i (show (sentNote src x.leg + 1)) ] ] [ HH.text "+" ]
            ]
          else [] ) <>
        case valueOf x.leg.dest of
          -- the channel of an instrument is not the player's to step: it is
          -- the column
          Just _ | isInstrument (columnOf env.continuo env.ports x.leg.dest) -> []
          Just v ->
            [ HH.span [ cls "field" ] [ HH.text v.field ]
            , HH.button [ HE.onClick \_ -> env.onEdits [ SetField src x.i v.field (show (v.value - 1)) ] ] [ HH.text "−" ]
            , HH.span [ cls "val" ] [ HH.text (show v.value) ]
            , HH.button [ HE.onClick \_ -> env.onEdits [ SetField src x.i v.field (show (v.value + 1)) ] ] [ HH.text "+" ]
            ]
          Nothing -> [ HH.span [ cls "field" ] [ HH.text "details in the ledger" ] ]
        <>
          [ HH.label_
              [ HH.text "trim "
              , HH.input [ HP.value (show x.leg.offsetMs), HE.onValueChange \t -> env.onEdits [ SetOffset src x.i t ] ]
              , HH.text " ms"
              ]
          , HH.button [ HE.onClick \_ -> env.onEdits [ ToggleLeg src x.i ] ] [ HH.text (if x.leg.on then "on" else "off") ]
          , HH.button [ cls "remove", HE.onClick \_ -> env.onEdits [ RemoveLeg src x.i ] ] [ HH.text "remove" ]
          ]
      )
  whose = case _ of
    RM.SDrumLane i -> laneLabel i
    src -> RM.sourceLabel src
  -- ── sheets ────────────────────────────────────────────────────────────────
  sheet key =
    let
      sheetRows = concatMap (\src -> map (\x -> { src, i: x.i, leg: x.leg }) (legsIn env src key)) (if isMidiKey key then filter isDrum srcs else srcs)
      title = maybe key _.name (find (\c -> c.key == key) cols)
    in
      HH.div [ cls "matrix-sheet" ]
        [ HH.div [ cls "who" ]
            [ HH.text (title <> (if Str.take 7 key == "rample:" && not (contains (Pattern "Rample") title) then " · Rample" else ""))
            , HH.button [ cls "sheet-close", HE.onClick \_ -> env.onSheet Nothing ] [ HH.text "done" ]
            ]
        , if null sheetRows then HH.p [ cls "matrix-hint" ] [ HH.text "Nothing is routed here yet: add it in the grid, then set it here." ]
          else if key == "sample" then sampleSheet sheetRows
          else if isMidiKey key then notesSheet sheetRows
          else rampleSheet sheetRows
        ]
  -- An instrument's place in Continuo's mix: its level and its pan. Several
  -- instruments layered on one channel each have their own.
  mixer =
    let
      here = mapWithIndex (\i layer -> { n: i + 1, layer }) env.continuo
      slider lo hi step value title change =
        HH.input [ HP.type_ HP.InputRange, HP.min lo, HP.max hi, HP.step (HP.Step step), HP.value (show value), HP.title title
                 , HE.onValueInput \t -> maybe (env.onPick env.pick) change (Number.fromString t) ]
      mixRow x =
        HH.tr_
          [ HH.th_ [ HH.text x.layer.name ]
          , HH.td_ [ slider (-40.0) 6.0 0.5 x.layer.levelDb "level, in dB: 0 is the instrument's own" (env.onMix x.n <<< Continuo.Level) ]
          , HH.td_ [ HH.text (levelText x.layer.levelDb) ]
          , HH.td_ [ slider (-1.0) 1.0 0.05 x.layer.pan "pan: left to right" (env.onMix x.n <<< Continuo.Pan) ]
          , HH.td_ [ HH.text (panText x.layer.pan) ]
          , HH.td_ [ HH.button [ HE.onClick \_ -> env.onMix x.n (Continuo.Level 0.0) ] [ HH.text "0 dB" ]
                   , HH.button [ HE.onClick \_ -> env.onMix x.n (Continuo.Pan 0.0) ] [ HH.text "centre" ] ]
          ]
    in
      if null here then HH.p [ cls "matrix-hint" ] [ HH.text "Continuo is not answering: start it from the chart, and its instruments appear here." ]
      else HH.div_
        [ HH.p [ cls "matrix-hint" ] [ HH.text "Click an empty cell to play a voice on an instrument, its × to stop. Below, where each instrument sits in Continuo's mix. Continuo remembers both across restarts." ]
        , HH.p [ cls "matrix-hint" ] [ HH.text (case env.continuoOutput of
            Continuo.Device name -> "Continuo is playing to " <> name <> "."
            Continuo.DefaultOutput -> "Continuo is playing to the output that was the Mac's default when it started; it does not follow a change."
            Continuo.Unanswered -> "") ]
        , HH.div [ cls "presets" ]
            [ HH.button [ HE.onClick \_ -> env.onPanic, HP.title "every note off in every instrument: for a note that will not stop" ] [ HH.text "all notes off" ] ]
        , HH.table [ cls "sheet" ]
            [ HH.thead_ [ HH.tr_ (map (\h -> HH.th_ [ HH.text h ]) [ "instrument", "level", "", "pan", "", "" ]) ]
            , HH.tbody_ (map mixRow here)
            ]
        ]
  levelText db = (if db > 0.0 then "+" else "") <> show (Number.round (db * 10.0) / 10.0) <> " dB"
  panText p
    | p < -0.02 = "L " <> show (Int.round (negate p * 100.0))
    | p > 0.02 = "R " <> show (Int.round (p * 100.0))
    | otherwise = "centre"
  -- The note each lane sends this port: a Drum Rack's pads (lane n, pad n),
  -- GM, or set lane by lane.
  notesSheet legs =
    HH.div_
      [ HH.p [ cls "matrix-hint" ] [ HH.text "The note each lane sends to this port. Pads: lane 1 plays the Drum Rack's first pad (C1, 36), lane 16 its last (D#2, 51). GM: the General MIDI drum note. Or set any lane's own." ]
      , HH.div [ cls "presets" ]
          [ HH.button [ HE.onClick \_ -> env.onEdits (map (\r -> SetNote r.src r.i (show (padOf r.src))) legs), HP.title RM.padsLabel ] [ HH.text "Drum Rack pads" ]
          , HH.button [ HE.onClick \_ -> env.onEdits (map (\r -> SetNote r.src r.i "") legs), HP.title "each lane's General MIDI drum note" ] [ HH.text "GM" ]
          ]
      , HH.table [ cls "sheet" ]
          [ HH.thead_ [ HH.tr_ (map (\h -> HH.th_ [ HH.text h ]) [ "lane", "note", "" ]) ]
          , HH.tbody_ (map noteRow legs)
          ]
      ]
  noteRow r =
    HH.tr_
      [ HH.th_ [ HH.text (whose r.src) ]
      , HH.td_ [ HH.input [ cls "num", HP.value (show (sentNote r.src r.leg)), HE.onValueChange \t -> env.onEdits [ SetNote r.src r.i t ] ] ]
      , HH.td_ [ HH.text (noteName (sentNote r.src r.leg) <> (if r.leg.note < 0 then " · GM" else if isPad r.src r.leg then " · pad " <> show (sentNote r.src r.leg - 35) else "")) ]
      ]
  padOf = case _ of
    RM.SDrumLane i -> RM.drumPad i
    _ -> 36
  rampleSheet legs =
    HH.div_
      [ HH.p [ cls "matrix-hint" ] [ HH.text "What the card is set up for: which note fires each voice (SETTINGS > SPx), how the card is sliced, the note of slice 0, and how far ahead the slice control lands." ]
      , HH.table [ cls "sheet" ]
          [ HH.thead_ [ HH.tr_ (map (\h -> HH.th_ [ HH.text h ]) [ "", "voice", "trigger", "slices", "slice 0", "settle ms", "ch" ]) ]
          , HH.tbody_ (map rampleRow legs)
          ]
      ]
  rampleRow r = case r.leg.dest of
    RM.DRample d ->
      HH.tr_
        [ HH.th_ [ HH.text (whose r.src) ]
        , num r "voice" d.voice, num r "trigger" d.trigger, num r "slots" d.slots
        , num r "pitchOfSlot0" d.pitchOfSlot0, num r "settleMs" d.settleMs, num r "channel" d.channel ]
    RM.DRamplePoly d ->
      HH.tr_
        [ HH.th_ [ HH.text (whose r.src) ]
        , HH.td_ [ HH.text "poly" ]
        , HH.td_ (mapWithIndex (\k t -> numIn r ("trig" <> show (k + 1)) t) d.triggers)
        , num r "slots" d.slots, num r "pitchOfSlot0" d.pitchOfSlot0, HH.td_ [], num r "channel" d.channel ]
    _ -> HH.tr_ []
  sampleSheet legs =
    HH.table [ cls "sheet" ]
      [ HH.thead_ [ HH.tr_ (map (\h -> HH.th_ [ HH.text h ]) [ "", "set", "sample", "from %", "to %", "reverse", "gain %", "chop", "" ]) ]
      , HH.tbody_ (map sampleRow legs)
      ]
  sampleRow r = case r.leg.dest of
    RM.DSample d ->
      HH.tr_
        [ HH.th_ [ HH.text (whose r.src) ]
        , HH.td_
            [ HH.select [ HE.onValueChange \v -> env.onEdits [ SetSampleSet r.src r.i v ] ]
                (map (\set -> HH.option [ HP.value set.name, HP.selected (set.name == d.set) ] [ HH.text set.name ])
                   (if Array.any (\x -> x.name == d.set) env.sampleSets then env.sampleSets else snoc env.sampleSets { name: d.set, samples: 0 }))
            ]
        , num r "n" d.n, num r "begin" d.begin, num r "end" d.end
        , HH.td_ [ HH.input [ HP.type_ HP.InputCheckbox, HP.checked d.reverse, HE.onChecked \b -> env.onEdits [ SetField r.src r.i "reverse" (if b then "1" else "0") ] ] ]
        , num r "gain" d.gain, num r "chop" d.chop
        , HH.td_ [ HH.button [ HE.onClick \_ -> env.onAudition r.leg.dest, HP.title "hear it now, through the rig" ] [ HH.text "▶" ] ]
        ]
    _ -> HH.tr_ []
  num r field v = HH.td_ [ numIn r field v ]
  numIn r field v =
    HH.input [ cls "num", HP.value (show v), HE.onValueChange \t -> env.onEdits [ SetField r.src r.i field t ] ]
  -- the open sheet is this column's, whichever kit pad it is on
  sheetIs k = map (Str.takeWhile (_ /= Str.codePointFromChar '@')) env.sheet == Just k
  -- a kit's sheet carries its chosen pad: `geode:<name>@<pad>`
  synthOf key = Str.stripPrefix (Pattern "geode:") key >>= \n -> Synth.find (Str.takeWhile (_ /= Str.codePointFromChar '@') n) env.synths
  kitPadOf key = case Str.split (Pattern "@") key of
    [ _, p ] -> fromMaybe 1 (Int.fromString p)
    _ -> 1
  hasSheet key = key == newSynthKey || maybe false (const true) (synthOf key) || key == "sample" || Str.take 7 key == "rample:" || (isMidiKey key && laneLegs key) || isContinuoKey key
  isMidi = case _ of
    RM.DMidi _ -> true
    _ -> false

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

columnsText :: Int -> String
columnsText n = show n <> (if n == 1 then " column" else " columns")

-- | A drum lane as the matrix names it: its number, 1..16, and its drum.
laneLabel :: Int -> String
laneLabel i = show (i + 1) <> " " <> P.laneName i

-- | The note a source's leg sends: its own, or the lane's GM note.
sentNote :: RM.Source -> RM.Leg -> Int
sentNote src leg
  | leg.note >= 0 = leg.note
  | otherwise = case src of
      RM.SDrumLane i -> P.laneNote i
      _ -> 36

noteTitle :: RM.Source -> RM.Leg -> String
noteTitle src leg = "note " <> show (sentNote src leg) <> " (" <> noteName (sentNote src leg) <> " in Ableton)"

-- | A note as Ableton names it: C1 = 36, middle C = C3.
noteName :: Int -> String
noteName n = fromMaybe "?" (names Array.!! (n `mod` 12)) <> show (n / 12 - 2)
  where
  names = [ "C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B" ]

isMidiKey :: String -> Boolean
isMidiKey key = Str.take 5 key == "midi:"
