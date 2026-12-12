-- | **A synth's sources, in its chamber**: its LFOs and envelopes, each a
-- | small card (docs/kb/plans/cenote.md, step 4). What they move is chosen
-- | at the knob, in its jack (`Geode.Rack`); here is what they are.
-- |
-- | The envelope is drawn with Selene's own geometry (`Selene.EnvDraw`) and
-- | starts from Selene's library of shapes (`Selene.EnvLibrary`), so an
-- | envelope reads the same here as on the FH-2's page. Selene's drag handles
-- | live inside its component and are not reused yet: here the numbers are
-- | sliders.
module Triggerfish.Geode.ModPanel (view) where

import Prelude

import Data.Array (mapWithIndex)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (fromMaybe, maybe)
import Data.Number as Number
import Data.Number.Format (fixed, toStringWith)
import Data.String as Str
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reef.Selene.Model (EnvSlot, LfoWave(..), ModSlot, lfoWaves, waveName)
import Triggerfish.Geode.Modulation (Jack, Lfo, Source(..))
import Data.Tuple (Tuple(..), fst)
import Foreign.Object as Object
import Triggerfish.Geode.Rack (SynthEdit(..))
import Triggerfish.Geode.Synth (Synth)
import Triggerfish.Selene.EnvDraw as Draw
import Triggerfish.Selene.EnvLibrary as Library

view :: forall w i. (SynthEdit -> i) -> Synth -> HH.HTML w i
view onEdit s =
  HH.div [ cls "sources" ]
    ( mapWithIndex (lfoCard onEdit s) s.mod.lfos
      <> mapWithIndex (envCard onEdit s) s.mod.envelopes )

-- | What a source moves: the knobs jacked to it.
patchedTo :: Synth -> Source -> String
patchedTo s src =
  case Array.filter (\(Tuple _ j) -> j.source == src) (Object.toUnfoldable s.mod.jacks :: Array (Tuple String Jack)) of
    [] -> "patched to nothing yet: choose it in a knob's jack"
    xs -> "moves " <> Str.joinWith ", " (map fst xs)

-- ── LFO ─────────────────────────────────────────────────────────────────────

lfoCard :: forall w i. (SynthEdit -> i) -> Synth -> Int -> Lfo -> HH.HTML w i
lfoCard onEdit s i l =
  HH.section [ cls "source lfo" ]
    [ HH.h3_ [ HH.text ("LFO " <> show (i + 1)) ]
    , HH.p [ cls "patched" ] [ HH.text (patchedTo s (FromLfo i)) ]
    , HH.div [ cls "waves", HP.attr (HH.AttrName "role") "group", HP.attr (HH.AttrName "aria-label") "Shape" ]
        ( lfoWaves <#> \w ->
            HH.button [ cls (if l.slot.wave == w then "on" else ""), HE.onClick \_ -> set (l { slot = only w l.slot }) ] [ HH.text (waveName w) ] )
    , slider "rate" (if l.tempo then "cycles a beat" else "Hz") 0.0 1.0 0.001 (rateToKnob l.slot.rate)
        (rateText l) \v -> set (l { slot = l.slot { rate = knobToRate v } })
    , HH.div [ cls "row" ]
        [ HH.span [ cls "field" ] [ HH.text "clock" ]
        , HH.button [ cls (if l.tempo then "" else "on"), HE.onClick \_ -> set (l { tempo = false }) ] [ HH.text "free" ]
        , HH.button [ cls (if l.tempo then "on" else ""), HE.onClick \_ -> set (l { tempo = true }), HP.title "locked to the tempo the pages share" ] [ HH.text "tempo" ]
        ]
    , slider "spread" "each voice offset by this much of a cycle" 0.0 1.0 0.01 l.spread (toStringWith (fixed 2) l.spread)
        \v -> set (l { spread = v })
    ]
  where
  set l' = onEdit (SetLfo s.name i l')

-- | A slot playing one shape at full swing, as Selene's shape buttons do.
only :: LfoWave -> ModSlot -> ModSlot
only w sl =
  sl { wave = w, sin = amp WaveSin, sqr = amp WaveSqr, tri = amp WaveTri, saw = amp WaveSaw, rnd = amp WaveRnd, nse = amp WaveNse }
  where
  amp x = if x == w then 1.0 else 0.0

-- | Rate on a log knob: 0.02 to 20 cycles (a second, or a beat).
rateToKnob :: Number -> Number
rateToKnob r = (Number.log (max 0.02 r) - Number.log 0.02) / (Number.log 20.0 - Number.log 0.02)

knobToRate :: Number -> Number
knobToRate v = Number.round (0.02 * Number.pow 1000.0 v * 1000.0) / 1000.0

rateText :: Lfo -> String
rateText l = toStringWith (fixed 3) l.slot.rate <> (if l.tempo then " / beat" else " Hz")

-- ── Envelope ────────────────────────────────────────────────────────────────

envCard :: forall w i. (SynthEdit -> i) -> Synth -> Int -> EnvSlot -> HH.HTML w i
envCard onEdit s i e =
  HH.section [ cls "source env" ]
    [ HH.h3_ [ HH.text ("Env " <> show (i + 1)) ]
    , HH.p [ cls "patched" ] [ HH.text (patchedTo s (FromEnvelope i)) ]
    , drawing e
    , HH.div [ cls "row" ]
        [ HH.span [ cls "field" ] [ HH.text "start from" ]
        , HH.select [ HE.onValueChange \t -> maybe (set e) (\st -> set (keepDepth st.slot)) (Int.fromString t >>= Library.starterAt) ]
            ( [ HH.option [ HP.value "", HP.selected true, HP.disabled true ] [ HH.text (fromMaybe "a shape…" (Library.nameOf e)) ] ]
              <> mapWithIndex (\k st -> HH.option [ HP.value (show k) ] [ HH.text st.name ]) Library.starters )
        ]
    , int "attack" "" 127 e.attack \v -> e { attack = v }
    , int "decay" "" 127 e.decay \v -> e { decay = v }
    , int "sustain" "a level, held while the note is" 127 e.sustain \v -> e { sustain = v }
    , int "release" "" 127 e.release \v -> e { release = v }
    , HH.div [ cls "row" ]
        [ HH.span [ cls "field" ] [ HH.text "time range" ]
        , HH.select [ HE.onValueChange \t -> maybe (set e) (\v -> set (e { timeRange = v })) (Int.fromString t) ]
            ( Array.range 0 7 <#> \k ->
                HH.option [ HP.value (show k), HP.selected (e.timeRange == k) ] [ HH.text (msText (Draw.bucketMs k)) ] )
        ]
    , int "depth" "64 moves nothing; below inverts" 127 e.depth \v -> e { depth = v }
    , int "velocity" "64: velocity does nothing; above, soft notes move less" 127 e.velDepth \v -> e { velDepth = v }
    , int "random" "each note's depth varied by up to this" 127 e.randomDepth \v -> e { randomDepth = v }
    , int "attack curve" "64 straight" 127 e.attackShape \v -> e { attackShape = v }
    , int "decay curve" "64 straight" 127 e.decayShape \v -> e { decayShape = v }
    , int "release curve" "64 straight" 127 e.releaseShape \v -> e { releaseShape = v }
    ]
  where
  set e' = onEdit (SetEnvelope s.name i e')
  int label tip hi v f = slider label tip 0.0 (Int.toNumber hi) 1.0 (Int.toNumber v) (show v) \x -> set (f (Int.round x))
  -- a starter is a shape: keep the depth and velocity this one has
  keepDepth st = st { depth = e.depth, velDepth = e.velDepth, randomDepth = e.randomDepth }

drawing :: forall w i. EnvSlot -> HH.HTML w i
drawing e =
  svg "svg" [ attr "viewBox" "0 0 240 64", attr "width" "100%", attr "height" "64", attr "class" "envdraw" ]
    [ svg "line" [ attr "x1" "0", attr "x2" "240", attr "y1" (show fig.baseline), attr "y2" (show fig.baseline), attr "class" "base" ] []
    , svg "polyline" [ attr "points" (Str.joinWith " " (map (\p -> show p.x <> "," <> show p.y) fig.curve)), attr "stroke" fig.ink, attr "class" "curve" ] []
    ]
  where
  fig = Draw.figure { w: 240.0, h: 64.0 } e
  svg n = HH.elementNS (HH.Namespace "http://www.w3.org/2000/svg") (HH.ElemName n)
  attr k v = HP.attr (HH.AttrName k) v

msText :: Number -> String
msText ms = if ms >= 1000.0 then show (Int.round (ms / 1000.0)) <> " s" else show (Int.round ms) <> " ms"

-- ── shared ──────────────────────────────────────────────────────────────────

slider :: forall w i. String -> String -> Number -> Number -> Number -> Number -> String -> (Number -> i) -> HH.HTML w i
slider label tip lo hi step v readout change =
  HH.label [ cls "row", HP.title tip ]
    [ HH.span [ cls "field" ] [ HH.text label ]
    , HH.input [ HP.type_ HP.InputRange, HP.min lo, HP.max hi, HP.step (HP.Step step), HP.value (show v)
               , HE.onValueInput \t -> change (fromMaybe v (Number.fromString t)) ]
    , HH.span [ cls "val" ] [ HH.text readout ]
    ]

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName
