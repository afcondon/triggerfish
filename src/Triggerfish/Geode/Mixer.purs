-- | **The Geode mixer**, a Dashboard modal: each synth's level, mute and meter,
-- | the master's level and the limiter, and how hard the limiter works.
-- |
-- | A modal for now (AC, 2026-12-11); its place in the end is a box in the
-- | flow chart, clicked open.
-- |
-- | The meters come from the pages that play Geode (`Triggerfish.Geode.Mix`):
-- | each has its own master and limiter, so the master's meter and the
-- | limiter's reading are shown page by page, and a synth played on two pages
-- | shows the louder.
module Triggerfish.Geode.Mixer
  ( Env
  , Heard
  , view
  ) where

import Prelude

import Data.Array (null)
import Data.Array as Array
import Data.Foldable (maximum)
import Data.Maybe (fromMaybe)
import Data.Number as Number
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Triggerfish.Geode.Firmware (firmwareLabel)
import Triggerfish.Geode.Mix (Mix, MeterFrame, MixEdit(..), dbOfGain, maxDb, minDb, strip)
import Triggerfish.Geode.Synth (Synth)

-- | A page's last meter frame, and when it came (ms).
type Heard = { frame :: MeterFrame, at :: Number }

type Env i =
  { mix :: Mix
  , synths :: Array Synth
  , heard :: Array Heard
  , now :: Number
  , onEdit :: MixEdit -> i
  , onClose :: i
  }

cls :: forall r i. String -> HH.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

view :: forall w i. Env i -> HH.HTML w i
view env =
  HH.div [ cls "matrix-modal", HP.attr (HH.AttrName "role") "dialog" ]
    [ HH.div [ cls "matrix-backdrop", HE.onClick \_ -> env.onClose ] []
    , HH.div [ cls "matrix-card geode-mixer" ]
        [ HH.div [ cls "matrix-top" ]
            [ HH.div [ cls "matrix-switch" ] [ HH.span [ cls "matrix-tab on" ] [ HH.text "Geode mix" ] ]
            , HH.button [ cls "matrix-close", HE.onClick \_ -> env.onClose, HP.title "Close (Esc)" ] [ HH.text "×" ]
            ]
        , HH.div [ cls "matrix-scroll" ]
            [ HH.p [ cls "matrix-hint" ]
                [ HH.text "Each synth's level, on top of 12 dB of headroom and a trim by its pool (1/√voices, so a chord on four voices is not four times as loud), then the master and a limiter before the speakers. Every page that plays Geode follows these as you move them; its meters show here while it sounds." ]
            , HH.table [ cls "sheet" ]
                [ HH.thead_ [ HH.tr_ (map (\h -> HH.th_ [ HH.text h ]) [ "synth", "level", "", "", "meter" ]) ]
                , HH.tbody_ (map synthRow env.synths <> [ masterRow ])
                ]
            , HH.div [ cls "geode-pages" ] pages
            ]
        ]
    ]
  where
  fresh = Array.filter (\h -> env.now - h.at < 2000.0) env.heard
  peakOf name = fromMaybe 0.0 (maximum (Array.concatMap (\h -> map _.peak (Array.filter (\x -> x.name == name) h.frame.synths)) fresh))
  synthRow s =
    let st = strip s.name env.mix
    in HH.tr ([ cls (if st.mute then "muted" else "") ])
         [ HH.th [ HP.title (firmwareLabel s.firmware <> ", " <> show s.voices <> " voices") ] [ HH.text s.name ]
         , HH.td_ [ fader st.levelDb (env.onEdit <<< SetLevel s.name) ]
         , HH.td [ cls "db" ] [ HH.text (dbText st.levelDb) ]
         , HH.td_ [ HH.button [ cls (if st.mute then "on" else ""), HE.onClick \_ -> env.onEdit (ToggleMute s.name) ] [ HH.text (if st.mute then "muted" else "mute") ]
                  , HH.button [ HE.onClick \_ -> env.onEdit (SetLevel s.name 0.0), HP.title "back to 0 dB" ] [ HH.text "0 dB" ] ]
         , HH.td_ [ meter (peakOf s.name) ]
         ]
  masterRow =
    HH.tr [ cls "master" ]
      [ HH.th_ [ HH.text "master" ]
      , HH.td_ [ fader env.mix.masterDb (env.onEdit <<< SetMaster) ]
      , HH.td [ cls "db" ] [ HH.text (dbText env.mix.masterDb) ]
      , HH.td_ [ HH.button [ cls (if env.mix.limiter then "on" else ""), HE.onClick \_ -> env.onEdit ToggleLimiter
                           , HP.title "a limiter before the speakers (a fast compressor, then a soft clip): what was clipping is held down and rounded off instead" ]
                   [ HH.text (if env.mix.limiter then "limiter on" else "limiter off") ]
               , HH.button [ HE.onClick \_ -> env.onEdit (SetMaster 0.0), HP.title "back to 0 dB" ] [ HH.text "0 dB" ] ]
      , HH.td_ [ meter (fromMaybe 0.0 (maximum (map _.frame.master fresh))) ]
      ]
  pages
    | null fresh = [ HH.p [ cls "matrix-hint" ] [ HH.text "No page is sounding Geode just now." ] ]
    | otherwise = map pageLine fresh
  pageLine h =
    HH.p [ cls "matrix-hint" ]
      [ HH.text (h.frame.page <> ": out " <> peakText h.frame.master
          <> (if h.frame.reduction < -0.1 then ", the limiter pulling down " <> show (round1 (negate h.frame.reduction)) <> " dB" else ", the limiter idle")) ]
  fader db change =
    HH.input [ HP.type_ HP.InputRange, HP.min minDb, HP.max maxDb, HP.step (HP.Step 0.5), HP.value (show db)
             , HP.title "level, in dB", HE.onValueInput \t -> change (fromMaybe db (Number.fromString t)) ]

-- | A peak meter from −60 dBFS to 0, red at the top 1 dB.
meter :: forall w i. Number -> HH.HTML w i
meter peak =
  let db = dbOfGain peak
      frac = clamp 0.0 1.0 ((db + 60.0) / 60.0)
      hot = db > -1.0
  in HH.div [ cls "geode-meter", HP.title (peakText peak) ]
       [ HH.div [ cls ("fill" <> if hot then " hot" else ""), HP.style ("width: " <> show (frac * 100.0) <> "%") ] [] ]

peakText :: Number -> String
peakText p = if p < 1.0e-4 then "silent" else show (round1 (dbOfGain p)) <> " dBFS"

dbText :: Number -> String
dbText db = (if db > 0.0 then "+" else "") <> show (round1 db) <> " dB"

round1 :: Number -> Number
round1 x = Number.round (x * 10.0) / 10.0

