-- | **A synth's sheet**: what the dashboard's matrix opens on a Geode synth's
-- | column. Its firmware, its pool of voices and how notes are given to them,
-- | and its patch, every param by name.
-- |
-- | A param the patch does not set is drawn as the firmware's own default; its
-- | value is not shown, because `firmwares.js` does not carry defaults yet
-- | (asked of the Mini). Setting one writes it into the patch; `×` takes it out
-- | again, and the synth reloads to the firmware's value.
module Triggerfish.Geode.Rack
  ( SynthEdit(..)
  , applyEdit
  , newName
  , sheet
  , newSheet
  , control
  , readout
  , row
  ) where

import Prelude
import Data.Ord (abs)

import Data.Array (filter, find, length, mapWithIndex, null, partition, range, (!!))
import Data.Array as Array
import Data.Int (floor, round)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number as Number
import Data.Number.Format (fixed, toStringWith)
import Data.String as String
import Foreign.Object as Object
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Triggerfish.Geode as Geode
import Triggerfish.Geode.Firmware (Firmware(..), allFirmwares, firmwareKey, firmwareLabel, firmwareModule, firmwareSummary, isKit, ownsVoices)
import Reef.Balistes.Kit (canonKit, laneNote)
import Triggerfish.Geode.Panels (Kind(..), ParamSpec, Panels, paramsOf)
import Triggerfish.Geode.Synth (Synth)
import Triggerfish.Geode.Modulation (Jack, Lfo, Modulation)
import Triggerfish.Geode.Modulation as Modulation
import Reef.Selene.Model (EnvSlot)
import Triggerfish.Geode.Synth as Synth
import Triggerfish.Geode.Tween (TweenTo)
import Triggerfish.Geode.Tween as Tween


data SynthEdit
  = AddSynth Firmware
  | RemoveSynth String
  | SetVoices String Int
  | CycleAssign String
  | CycleOverflow String
  | SetParam String String Number
  | ClearParam String String
  -- Cenote's modulation: a knob's jack (Nothing pulls the cable), an LFO,
  -- an envelope
  | SetJack String String (Maybe Jack)
  | SetLfo String Int Lfo
  | SetEnvelope String Int EnvSlot
  -- a whole sound at once: a preset chosen, or an undo
  | UseSound String { patch :: Synth.Patch, mod :: Modulation, preset :: Maybe String, tween :: Maybe TweenTo }
  -- the sound to tween to, or none
  | SetTween String (Maybe TweenTo)

applyEdit :: SynthEdit -> Array Synth -> Array Synth
applyEdit e xs = case e of
  AddSynth f -> Array.snoc xs (Synth.newSynth (newName f xs) f)
  RemoveSynth n -> filter (\s -> s.name /= n) xs
  SetVoices n v -> on n _ { voices = clamp Synth.minVoices Synth.maxVoices v }
  CycleAssign n -> on n \s -> s { assign = Synth.nextAssign s.assign }
  CycleOverflow n -> on n \s -> s { overflow = Synth.nextOverflow s.overflow }
  SetParam n p v -> on n \s -> s { patch = Object.insert p v s.patch }
  ClearParam n p -> on n \s -> s { patch = Object.delete p s.patch }
  SetJack n p j -> on n \s -> s { mod = s.mod { jacks = maybe (Object.delete p) (Object.insert p) j s.mod.jacks } }
  SetLfo n i l -> on n \s -> s { mod = s.mod { lfos = fromMaybe s.mod.lfos (Array.updateAt i l s.mod.lfos) } }
  UseSound n snd -> on n _ { patch = snd.patch, mod = snd.mod, preset = snd.preset, tween = snd.tween }
  SetTween n to -> on n _ { tween = to }
  SetEnvelope n i en -> on n \s -> s { mod = s.mod { envelopes = fromMaybe s.mod.envelopes (Array.updateAt i en s.mod.envelopes) } }
  where
  on n f = map (\s -> if s.name == n then f s else s) xs

-- | A name for a new synth on a firmware: the firmware's own, then `-2`,
-- | `-3`. Names are what routes store (`geode:<name>`), so they never hold a
-- | colon and are never reused while a synth has them.
newName :: Firmware -> Array Synth -> String
newName f xs = fromMaybe base (find free ([ base ] <> map (\i -> base <> "-" <> show i) (range 2 99)))
  where
  base = firmwareKey f
  free n = isNothing (Synth.find n xs)

-- | `onClose` is the sheet's "done", where it opens over something (the
-- | routing grid); Cenote's chambers have nothing to close.
-- | `jacks`: draw a jack beside each knob (Cenote), or not (the routing grid).
-- | `part`: the sheet is one part of a parts synth (Cenote's view of it,
-- | `Geode.Parts`), which allocates its own voices, at most four.
type Callbacks i = { onEdit :: SynthEdit -> i, onClose :: Maybe i, jacks :: Boolean, part :: Maybe Int }

-- | The head of a sheet: whose it is, and, over the routing grid, a way into
-- | its chamber in Cenote and the "done" that closes it.
head :: forall w i. Callbacks i -> Maybe String -> String -> HH.HTML w i
head cb chamber title =
  HH.div [ cls "who" ]
    ( [ HH.text title ]
      <> case cb.onClose of
           Just close ->
             maybe [] (\n -> [ HH.a [ cls "to-cenote", HP.href ("cenote.html#" <> n), HP.title "shape this synth in Cenote, with room to play it" ] [ HH.text "open in Cenote \x2197" ] ]) chamber
               <> [ HH.button [ cls "sheet-close", HE.onClick \_ -> close ] [ HH.text "done" ] ]
           Nothing -> []
    )

-- | The sheet for one synth. A kit's shows one pad at a time: `pad` (from
-- | 1), chosen with `onPad`.
sheet :: forall w i. Callbacks i -> (Int -> i) -> Int -> Panels -> Synth -> HH.HTML w i
sheet cb onPad pad panels s
  | isKit s.firmware = kitSheet cb onPad pad panels s
  | otherwise = synthSheet cb panels s

-- | A kit's sheet: its sixteen pads, named for the Balistes lanes whose
-- | notes strike them by default, then the chosen pad's own patch, then the
-- | kit's gain. Every value is a param of the one module (`pad3.decay`).
kitSheet :: forall w i. Callbacks i -> (Int -> i) -> Int -> Panels -> Synth -> HH.HTML w i
kitSheet cb onPad pad panels s =
  let
    params = paramsOf s.firmware panels
    prefix = "pad" <> show pad <> "."
    padParams = filter (\p -> isJust (String.stripPrefix (String.Pattern prefix) p.name)) params
    kitParams = filter (\p -> isNothing (String.stripPrefix (String.Pattern "pad") p.name)) params
    padName n = maybe ("pad " <> show n) _.name (canonKit !! (n - 1))
    keyOf n = maybe (laneNote (n - 1)) round (Object.lookup ("pad" <> show n <> ".key") s.patch)
  in
    HH.div [ cls "matrix-sheet geode-sheet" ]
      [ head cb (Just s.name) (s.name <> " · " <> firmwareLabel s.firmware <> " (" <> firmwareModule s.firmware <> " ×16)")
      , HH.p [ cls "matrix-hint" ] [ HH.text (firmwareSummary s.firmware <> ". A Balistes lane strikes the pad with its note; hats in one choke group cut each other.") ]
      , HH.div [ cls "geode-pads", HP.attr (HH.AttrName "role") "group", HP.attr (HH.AttrName "aria-label") "The kit's pads" ]
          ( range 1 16 <#> \n ->
              HH.button
                [ cls (if n == pad then "on" else ""), HE.onClick \_ -> onPad n
                , HP.title ("pad " <> show n <> " · struck by note " <> show (keyOf n))
                ]
                [ HH.text (padName n) ]
          )
      , if null padParams then HH.p [ cls "matrix-hint" ] [ HH.text "The kit's params come from /geode/firmwares.js, which this page could not read." ]
        else HH.table [ cls "geode-patch" ] (map (row cb { jacks = false } s) padParams)
      , if null kitParams then HH.text ""
        else HH.table [ cls "geode-patch kit-wide" ] (map (row cb { jacks = false } s) kitParams)
      , HH.div [ cls "geode-pool" ]
          [ HH.button [ cls "remove", HE.onClick \_ -> cb.onEdit (RemoveSynth s.name), HP.title "remove this kit: routes to it stay, shown as missing, until you remove them" ] [ HH.text "remove kit" ] ]
      ]

synthSheet :: forall w i. Callbacks i -> Panels -> Synth -> HH.HTML w i
synthSheet cb panels s =
  let
    -- the tween's second voice is the tween's to set (`Geode.Tween`)
    owned = Geode.hostOwned s.firmware <> Tween.engineOwned
    params = filter (\p -> not (p.name `Array.elem` owned)) (paramsOf s.firmware panels)
    split = partition _.panel params
    mostVoices = if isJust cb.part then 4 else Synth.maxVoices
  in
    HH.div [ cls "matrix-sheet geode-sheet" ]
      [ head cb (Just s.name) (s.name <> maybe "" (\n -> " · part " <> show n) cb.part <> " · " <> firmwareLabel s.firmware <> " (" <> firmwareModule s.firmware <> ")")
      , HH.p [ cls "matrix-hint" ] [ HH.text (firmwareSummary s.firmware) ]
      -- a count of voices only where it means one: not on a part playing
      -- another engine than Obsidian, nor on Opal, which keeps its own
      , if (isJust cb.part && s.firmware /= Obsidian) || s.firmware == Opal then HH.text "" else HH.div [ cls "geode-pool" ]
          ( [ HH.span [ cls "field" ] [ HH.text "voices" ]
            , HH.button [ HE.onClick \_ -> cb.onEdit (SetVoices s.name (s.voices - 1)), HP.disabled (s.voices <= Synth.minVoices) ] [ HH.text "−" ]
            , HH.span [ cls "val" ] [ HH.text (show s.voices) ]
            , HH.button [ HE.onClick \_ -> cb.onEdit (SetVoices s.name (s.voices + 1)), HP.disabled (s.voices >= mostVoices) ] [ HH.text "+" ]
            ]
            -- a part gives its notes to its voices itself: struck longest
            -- ago takes the next, and a pitch sounding is struck again there
            <> (if isJust cb.part || ownsVoices s.firmware then []
                else
                  [ HH.span [ cls "field" ] [ HH.text "a new note takes" ]
                  , HH.button [ HE.onClick \_ -> cb.onEdit (CycleAssign s.name), HP.title "which free voice a note takes: click for the next" ] [ HH.text (Synth.assignLabel s.assign) ]
                  , HH.span [ cls "field" ] [ HH.text "when all are busy" ]
                  , HH.button [ HE.onClick \_ -> cb.onEdit (CycleOverflow s.name), HP.title "what happens when every voice is sounding: click for the next" ] [ HH.text (Synth.overflowLabel s.overflow) ]
                  ])
            <> [ HH.button [ cls "remove", HE.onClick \_ -> cb.onEdit (RemoveSynth s.name), HP.title "remove this synth: routes to it stay, shown as missing, until you remove them" ] [ HH.text "remove synth" ] ]
          )
      , if null params then HH.p [ cls "matrix-hint" ] [ HH.text "This firmware's params come from /geode/firmwares.js, which this page could not read." ]
        else HH.table [ cls "geode-patch" ] (map (row cb s) split.yes)
      , if null split.no then HH.text ""
        else HH.details [ cls "geode-beyond" ]
          [ HH.summary_ [ HH.text ("beyond the panel (" <> show (length split.no) <> ")") ]
          , HH.table [ cls "geode-patch" ] (map (row cb s) split.no)
          ]
      ]

row :: forall w i. Callbacks i -> Synth -> ParamSpec -> HH.HTML w i
row cb s p =
  let
    value = Object.lookup p.name s.patch
    set v = cb.onEdit (SetParam s.name p.name v)
    clear = HH.button [ cls "clear", HE.onClick \_ -> cb.onEdit (ClearParam s.name p.name), HP.title "back to the firmware's own value", HP.disabled (isNothing value) ] [ HH.text "\x00d7" ]
  in
    HH.tr [ cls (if isNothing value then "unset" else "set") ]
      ([ HH.th [ HP.title p.name ] [ HH.text p.label ]
      , HH.td_ [ control p value set ]
      , HH.td [ cls "val" ] [ HH.text (maybe "default" (readout p) value) ]
      , HH.td_ [ clear ]
      ] <> (if cb.jacks && p.kind == Knob then [ jackCell cb s p ] else []))

-- | A knob's jack: what is patched into it, and how much. Unpatched, a
-- | quiet socket; patched, the source's name and its amount, -1 to 1.
jackCell :: forall w i. Callbacks i -> Synth -> ParamSpec -> HH.HTML w i
jackCell cb s p =
  let
    jack = Object.lookup p.name s.mod.jacks
    set j = cb.onEdit (SetJack s.name p.name j)
    -- an envelope's jack is an attenuator: an amount carried over loses its sign
    pick t = set (Modulation.sourceOfKey t <#> \src -> { source: src, amount: (if isEnvelope src then abs else identity) (maybe 0.5 _.amount jack) })
    isEnvelope = case _ of
      Modulation.FromEnvelope _ -> true
      _ -> false
  in
    HH.td [ cls ("jack" <> if isJust jack then " patched" else "") ]
      ( [ HH.select [ HE.onValueChange pick, HP.title "patch an LFO or an envelope into this knob" ]
            ( [ HH.option [ HP.value "", HP.selected (isNothing jack) ] [ HH.text "\x25CB" ] ]
              <> (Modulation.allSources <#> \src ->
                    HH.option [ HP.value (Modulation.sourceKey src), HP.selected (map _.source jack == Just src) ] [ HH.text (Modulation.sourceLabel src) ]) )
        ]
        <> case jack of
             Just j ->
               [ HH.input
                   [ HP.type_ HP.InputRange, HP.min (if isEnvelope j.source then 0.0 else -1.0), HP.max 1.0, HP.step (HP.Step 0.01), HP.value (show j.amount)
                   , HP.title (if isEnvelope j.source then "how far the envelope moves the knob: up to half its range, upward (invert with the envelope's depth)" else "how far it moves the knob: up to half its range either way; below 0 inverts")
                   , HE.onValueInput \t -> maybe (set (Just j)) (\a -> set (Just j { amount = a })) (Number.fromString t) ]
               , HH.span [ cls "amt" ] [ HH.text (toStringWith (fixed 2) j.amount) ]
               ]
             Nothing -> []
      )

control :: forall w i. ParamSpec -> Maybe Number -> (Number -> i) -> HH.HTML w i
control p value set = case p.kind of
  Choice ->
    HH.select [ HE.onValueChange \t -> maybe (set (fromMaybe 0.0 value)) set (Number.fromString t) ]
      ( [ HH.option [ HP.value "", HP.selected (isNothing value), HP.disabled true ] [ HH.text "default" ] ]
        <> mapWithIndex (\i o -> HH.option [ HP.value (show i), HP.selected (map round value == Just i) ] [ HH.text o ]) p.options )
  Toggle ->
    HH.button [ HE.onClick \_ -> set (if value == Just 1.0 then 0.0 else 1.0) ]
      [ HH.text (case value of
          Just 1.0 -> "on"
          Just _ -> "off"
          Nothing -> "default") ]
  Knob ->
    HH.input
      [ HP.type_ HP.InputRange, HP.min p.min, HP.max p.max, HP.step (HP.Step p.step)
      , HP.value (show (fromMaybe ((p.min + p.max) / 2.0) value))
      , HE.onValueInput \t -> maybe (set (fromMaybe p.min value)) set (Number.fromString t)
      ]

readout :: ParamSpec -> Number -> String
readout p v = case p.kind of
  Choice -> fromMaybe (show v) (Array.index p.options (floor v))
  Toggle -> if v >= 0.5 then "on" else "off"
  Knob
    | p.step >= 1.0 -> show (round v)
    | otherwise -> toStringWith (fixed 2) v

-- | Adding a synth: one per firmware.
newSheet :: forall w i. Callbacks i -> Array Synth -> HH.HTML w i
newSheet cb xs =
  HH.div [ cls "matrix-sheet geode-sheet" ]
    [ head cb Nothing "A new Geode synth"
    , HH.p [ cls "matrix-hint" ] [ HH.text "A firmware, a patch and a pool of voices. It gets a column here." ]
    , HH.div [ cls "geode-new" ] (allFirmwares <#> \f ->
        HH.button [ HE.onClick \_ -> cb.onEdit (AddSynth f), HP.title (firmwareSummary f) ]
          [ HH.b_ [ HH.text (firmwareLabel f) ], HH.text (" \x2192 " <> newName f xs) ])
    ]

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName
