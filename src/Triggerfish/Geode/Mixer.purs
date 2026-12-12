-- | **The Geode mixer**, a Dashboard modal: each synth's level, mute, sends and
-- | meter; the reverb's and the delay's returns, each with its effect, Geode's
-- | or the browser's own; the master's level and the limiter, and how hard the
-- | limiter works.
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
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as Number
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Triggerfish.Geode.Firmware (firmwareLabel)
import Foreign.Object as Object
import Triggerfish.Geode.Mix (Engine(..), Mix, MeterFrame, MixEdit(..), Send(..), allSends, dbOfGain, geodeFirmware, hostOwnedEffectParams, maxDb, minDb, returnOf, sendKey, sendLabel, sendOf, strip)
import Triggerfish.Geode.Panels (Panels, ParamSpec, paramsNamed)
import Triggerfish.Geode.Rack as Rack
import Triggerfish.Geode.Synth (Synth)

-- | A page's last meter frame, and when it came (ms).
type Heard = { frame :: MeterFrame, at :: Number }

type Env i =
  { mix :: Mix
  , synths :: Array Synth
  , heard :: Array Heard
  , now :: Number
  , panels :: Panels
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
                [ HH.text "Each synth's level, on top of 12 dB of headroom and a trim by its pool (1/√voices, so a chord on four voices is not four times as loud), and its sends to the reverb and the delay, taken after its fader. Each effect hears its sends in mono and returns in stereo, wet only, into the master, then a limiter before the speakers. Every page that plays Geode follows these as you move them; its meters show here while it sounds." ]
            , HH.table [ cls "sheet" ]
                [ HH.thead_ [ HH.tr_ (map (\h -> HH.th_ [ HH.text h ]) ([ "synth", "level", "", "" ] <> map (\b -> "→ " <> sendLabel b) allSends <> [ "meter" ])) ]
                , HH.tbody_ (map synthRow env.synths <> map returnRow allSends <> [ masterRow ])
                ]
            , HH.div [ cls "geode-effects" ] (Array.mapMaybe effectPanel allSends)
            , HH.div [ cls "geode-pages" ] pages
            ]
        ]
    ]
  where
  fresh = Array.filter (\h -> env.now - h.at < 2000.0) env.heard
  peakIn which name = fromMaybe 0.0 (maximum (Array.concatMap (\h -> map _.peak (Array.filter (\x -> x.name == name) (which h.frame))) fresh))
  peakOf = peakIn _.synths
  synthRow s =
    let st = strip s.name env.mix
    in HH.tr [ cls (if st.mute then "muted" else "") ]
         ([ HH.th [ HP.title (firmwareLabel s.firmware <> ", " <> show s.voices <> " voices") ] [ HH.text s.name ]
         , HH.td_ [ fader st.levelDb (env.onEdit <<< SetLevel s.name) ]
         , HH.td [ cls "db" ] [ HH.text (dbText st.levelDb) ]
         , HH.td_ [ HH.button [ cls (if st.mute then "on" else ""), HE.onClick \_ -> env.onEdit (ToggleMute s.name) ] [ HH.text (if st.mute then "muted" else "mute") ]
                  , HH.button [ HE.onClick \_ -> env.onEdit (SetLevel s.name 0.0), HP.title "back to 0 dB" ] [ HH.text "0 dB" ] ]
         ] <> map (sendCell s.name (\b -> sendOf b st)) allSends <> [ HH.td_ [ meter (peakOf s.name) ] ])
  sendCell name level b =
    let db = level b
    in HH.td [ cls "send" ]
         [ HH.input [ HP.type_ HP.InputRange, HP.min minDb, HP.max 0.0, HP.step (HP.Step 0.5), HP.value (show db)
                    , HP.title (name <> " to the " <> sendLabel b <> ", after its fader: " <> sendText db)
                    , HE.onValueInput \t -> env.onEdit (SetSend name b (fromMaybe db (Number.fromString t))) ]
         , HH.span [ cls "db" ] [ HH.text (sendText db) ]
         ]
  returnRow b =
    let rt = returnOf b env.mix
    in HH.tr [ cls ("return" <> if rt.mute then " muted" else "") ]
         ([ HH.th [ HP.title ("the " <> sendLabel b <> "'s return into the master") ] [ HH.text (sendLabel b <> " return") ]
          , HH.td_ [ fader rt.levelDb (env.onEdit <<< SetReturn b) ]
          , HH.td [ cls "db" ] [ HH.text (dbText rt.levelDb) ]
          , HH.td_ [ HH.button [ cls (if rt.mute then "on" else ""), HE.onClick \_ -> env.onEdit (ToggleReturnMute b) ] [ HH.text (if rt.mute then "muted" else "mute") ]
                   , HH.button [ cls "engine", HE.onClick \_ -> env.onEdit (SetEngine b (if rt.engine == Geode then Plain else Geode))
                               , HP.title (engineTitle b rt.engine) ]
                       [ HH.text (engineLabel b rt.engine) ] ]
          ] <> map (\_ -> HH.td_ []) allSends <> [ HH.td_ [ meter (peakIn _.returns (sendKey b)) ] ])
  masterRow =
    HH.tr [ cls "master" ]
      ([ HH.th_ [ HH.text "master" ]
      , HH.td_ [ fader env.mix.masterDb (env.onEdit <<< SetMaster) ]
      , HH.td [ cls "db" ] [ HH.text (dbText env.mix.masterDb) ]
      , HH.td_ [ HH.button [ cls (if env.mix.limiter then "on" else ""), HE.onClick \_ -> env.onEdit ToggleLimiter
                           , HP.title "a limiter before the speakers (a fast compressor, then a soft clip): what was clipping is held down and rounded off instead" ]
                   [ HH.text (if env.mix.limiter then "limiter on" else "limiter off") ]
               , HH.button [ HE.onClick \_ -> env.onEdit (SetMaster 0.0), HP.title "back to 0 dB" ] [ HH.text "0 dB" ] ]
      ] <> map (\_ -> HH.td_ []) allSends <> [ HH.td_ [ meter (fromMaybe 0.0 (maximum (map _.frame.master fresh))) ] ])
  -- a Geode effect's patch, under its return; the browser's own has none
  effectPanel b =
    let rt = returnOf b env.mix
        params = Array.filter (\p -> not (p.name `Array.elem` hostOwnedEffectParams)) (paramsNamed (geodeFirmware b) env.panels)
    in if rt.engine /= Geode then Nothing
       else Just $ HH.details [ cls "geode-effect", HP.prop (HH.PropName "open") true ]
         [ HH.summary_ [ HH.text (engineLabel b Geode <> ", the " <> sendLabel b <> (if b == Delay then ": its tempo is the page's clock's" else "")) ]
         , if null params then HH.p [ cls "matrix-hint" ] [ HH.text "Its params come from /geode/firmwares.js, which this page could not read." ]
           else HH.table [ cls "geode-patch" ] (map (paramRow b rt.params) params)
         ]
  paramRow b patch (p :: ParamSpec) =
    let value = Object.lookup p.name patch
    in HH.tr [ cls (if value == Nothing then "unset" else "set") ]
         [ HH.th [ HP.title p.name ] [ HH.text p.label ]
         , HH.td_ [ Rack.control p value (env.onEdit <<< SetEffectParam b p.name) ]
         , HH.td [ cls "val" ] [ HH.text (maybe "default" (Rack.readout p) value) ]
         , HH.td_ [ HH.button [ cls "clear", HE.onClick \_ -> env.onEdit (ClearEffectParam b p.name), HP.title "back to the firmware's own value", HP.disabled (value == Nothing) ] [ HH.text "\x00d7" ] ]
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

engineLabel :: Send -> Engine -> String
engineLabel b = case _, b of
  Geode, Reverb -> "Halite"
  Geode, Delay -> "Magnetite"
  Plain, _ -> "browser's own"

engineTitle :: Send -> Engine -> String
engineTitle b = case _, b of
  Geode, Reverb -> "Halite, Beads' reverb, from geode-web. Click for the browser's own."
  Geode, Delay -> "Magnetite, our tape delay, from geode-web. Click for the browser's own."
  Plain, Reverb -> "The browser's convolver on 2.4 s of decaying noise. Click for Halite."
  Plain, Delay -> "The browser's delay line: 375 ms, fed back through a low-pass. Click for Magnetite."

sendText :: Number -> String
sendText db = if db <= minDb then "off" else dbText db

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

