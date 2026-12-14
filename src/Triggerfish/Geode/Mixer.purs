-- | **The Geode mixer**, a Dashboard modal: each synth's level, mute, sends and
-- | meter; the reverb's and the delay's returns, each with its effect, Geode's
-- | or the browser's own; the master's level and the limiter, and how hard the
-- | limiter works.
-- |
-- | A view of its own on the Dashboard since 2026-12-12, beside the chart's
-- | and the routing (it began as a modal); its place in the end may also be a
-- | box in the flow chart, clicked open.
-- |
-- | The meters come from the pages that play Geode (`Triggerfish.Geode.Mix`):
-- | each has its own master and limiter, so the master's meter and the
-- | limiter's reading are shown page by page, and a synth played on two pages
-- | shows the louder.
module Triggerfish.Geode.Mixer
  ( Env
  , Heard
  , view
  , effects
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
import Triggerfish.Geode.Firmware (firmwareLabel, isParts)
import Triggerfish.Geode.Parts as Parts
import Data.String as String
import Foreign.Object as Object
import Triggerfish.Geode.Mix (Mix, MeterFrame, MixEdit(..), Send(..), allSends, dbOfGain, effectKey, effectLabel, hostOwnedEffectParams, maxDb, minDb, returnOf, sendKey, sendLabel, sendOf, strip)
import Triggerfish.Geode.Panels (Panels, ParamSpec, paramsNamed)
import Triggerfish.Geode.Rack as Rack
import Triggerfish.Geode.Synth (Synth, partCount)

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
  HH.div [ cls "matrix-card page geode-mixer" ]
        [ HH.div [ cls "matrix-scroll" ]
            [ HH.p [ cls "matrix-hint" ]
                [ HH.text "Each synth's level, on top of 12 dB of headroom and a trim by its pool (1/√voices, so a chord on four voices is not four times as loud), and its sends to the reverb and the delay, taken after its fader. Each effect hears its sends in mono and returns in stereo, wet only, into the master; the delay's return can also send its echoes into the reverb. Then a limiter before the speakers. Every page that plays Geode follows these as you move them; its meters show here while it sounds." ]
            , HH.table [ cls "sheet" ]
                [ HH.thead_ [ HH.tr_ (map (\h -> HH.th_ [ HH.text h ]) ([ "synth", "level", "", "" ] <> map (\b -> "→ " <> sendLabel b) allSends <> [ "meter" ])) ]
                , HH.tbody_ (Array.concatMap synthRows env.synths <> map returnRow allSends <> [ masterRow ])
                ]
            , effects { mix: env.mix, panels: env.panels, onEdit: env.onEdit }
            , HH.div [ cls "geode-pages" ] pages
            ]
        ]
  where
  fresh = Array.filter (\h -> env.now - h.at < 2000.0) env.heard
  peakIn which name = fromMaybe 0.0 (maximum (Array.concatMap (\h -> map _.peak (Array.filter (\x -> x.name == name) (which h.frame))) fresh))
  peakOf = peakIn _.synths
  -- a synth's strip; a parts synth's four, one per output, each with the
  -- parts it carries
  synthRows s
    | isParts s.firmware = Array.range 0 (Parts.outputs - 1) <#> \k ->
        let on = Array.filter (\n -> Parts.outOf s n == k) (Array.range 1 partCount)
        in busRow (Parts.busOf s.name k)
             (rowName s.name <> " · out " <> show (k + 1))
             ("output " <> show (k + 1) <> " of " <> s.name <> (if s.name == "odonus" then ", the heads Odonus and Melichthys share" else "") <> ": " <> (if Array.null on then "no part" else "part" <> (if Array.length on > 1 then "s " else " ") <> String.joinWith ", " (map show on)))
    | otherwise = [ busRow s.name (rowName s.name) (firmwareLabel s.firmware <> ", " <> show s.voices <> " voices") ]
  -- Odonus's parts are the heads of Odonus and Melichthys alike, and
  -- Melichthys's own synth only its ground's strings (AC, 2026-12-14)
  rowName = case _ of
    "odonus" -> "heads"
    "melichthys" -> "melichthys strings"
    n -> n
  busRow name label title =
    let st = strip name env.mix
    in HH.tr [ cls (if st.mute then "muted" else "") ]
         ([ HH.th [ HP.title title ] [ HH.text label ]
         , HH.td_ [ fader st.levelDb (env.onEdit <<< SetLevel name) ]
         , HH.td [ cls "db" ] [ HH.text (dbText st.levelDb) ]
         , HH.td_ [ HH.button [ cls (if st.mute then "on" else ""), HE.onClick \_ -> env.onEdit (ToggleMute name) ] [ HH.text (if st.mute then "muted" else "mute") ]
                  , HH.button [ HE.onClick \_ -> env.onEdit (SetLevel name 0.0), HP.title "back to 0 dB" ] [ HH.text "0 dB" ] ]
         ] <> map (sendCell name (\b -> sendOf b st)) allSends <> [ HH.td_ [ meter (peakOf name) ] ])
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
                   , HH.span [ cls "engine" ] [ HH.text (effectLabel b) ] ]
          ] <> map (feedCell b) allSends <> [ HH.td_ [ meter (peakIn _.returns (sendKey b)) ] ])
  -- the delay's return, into the reverb: the one return that sends
  feedCell from to = case from, to of
    Delay, Reverb ->
      let db = env.mix.delayToReverb
      in HH.td [ cls "send" ]
           [ HH.input [ HP.type_ HP.InputRange, HP.min minDb, HP.max 0.0, HP.step (HP.Step 0.5), HP.value (show db)
                      , HP.title ("the delay's echoes into the reverb, after the delay's return: " <> sendText db)
                      , HE.onValueInput \t -> env.onEdit (SetDelayToReverb (fromMaybe db (Number.fromString t))) ]
           , HH.span [ cls "db" ] [ HH.text (sendText db) ]
           ]
    _, _ -> HH.td_ []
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

-- | The two effects' settings, Magnetite's and Celestine's, as the Mixer
-- | shows them under its table and the flow chart's effects panel shows them
-- | on its own (a click on an effect's box, or E).
effects :: forall w i. { mix :: Mix, panels :: Panels, onEdit :: MixEdit -> i } -> HH.HTML w i
effects env = HH.div [ cls "geode-effects" ] (map effectPanel allSends)
  where
  effectPanel b =
    let rt = returnOf b env.mix
        all = paramsNamed (effectKey b) env.panels
        params = Array.filter (\p -> not (p.name `Array.elem` hostOwnedEffectParams)) all
        synced = Array.any (\p -> p.name == "tempo") all
    in HH.details [ cls "geode-effect", HP.prop (HH.PropName "open") true ]
         [ HH.summary_ [ HH.text (effectLabel b <> ", the " <> sendLabel b <> (if synced then ": its tempo is the page's clock's" else "")) ]
         , if null params then HH.p [ cls "matrix-hint" ] [ HH.text "Its params come from /geode/firmwares.js, which this page could not read." ]
           else HH.table [ cls "geode-patch" ] (map (paramRow b rt.patch) params)
         ]
  paramRow b patch (p :: ParamSpec) =
    let value = Object.lookup p.name patch
    in HH.tr [ cls (if value == Nothing then "unset" else "set") ]
         [ HH.th [ HP.title p.name ] [ HH.text p.label ]
         , HH.td_ [ Rack.control p value (env.onEdit <<< SetEffectParam b p.name) ]
         , HH.td [ cls "val" ] [ HH.text (maybe "default" (Rack.readout p) value) ]
         , HH.td_ [ HH.button [ cls "clear", HE.onClick \_ -> env.onEdit (ClearEffectParam b p.name), HP.title "back to the firmware's own value", HP.disabled (value == Nothing) ] [ HH.text "\x00d7" ] ]
         ]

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

