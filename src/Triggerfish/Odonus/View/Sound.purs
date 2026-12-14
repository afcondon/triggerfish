-- | The SOUND modal (AC, 2026-12-14): what each head sounds like, chosen
-- | here, behind the bar's SOUND chip beside VOICES.
-- |
-- | Out of the box the four heads play the `odonus` synth, a part each
-- | (`Geode.Instruments`): four mono voices, a string quartet. A head's row
-- | chooses its part's preset, Odonus's own shelf first, and links to Cenote
-- | for the knobs. A head that plays somewhere else (Ableton, the FH-2) says
-- | where, and PLAY HERE moves it to its part, muting its other routes (the
-- | matrix turns them back on).
module Triggerfish.Odonus.View.Sound
  ( HeadSound
  , headSounds
  , soundModal
  ) where

import Prelude

import Data.Array (elem, filter, find, mapMaybe, null, (!!), (..))
import Data.Maybe (Maybe(..), maybe)
import Data.String.Common (joinWith)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Triggerfish.Geode.Firmware (Firmware(..), isKit, isParts)
import Triggerfish.Geode.Instruments (Machine(..), Shelf, partOf, shelf)
import Triggerfish.Geode.Presets (Preset)
import Triggerfish.Geode.Synth (Synth)
import Triggerfish.Odonus.Grid.Types (Action(..), Slots)
import Triggerfish.Odonus.Grid.Widgets (engrave, headColor, roman, style)
import Triggerfish.Routing.Model as RM

-- | A head as the modal shows it: the synth it plays here (and its part),
-- | the sound on it, the presets to choose from; or, playing elsewhere,
-- | where.
type HeadSound =
  { head :: Int
  , synth :: Maybe String
  , part :: Maybe Int
  , sound :: Maybe String
  , shelf :: Shelf
  , elsewhere :: Array String
  }

headSounds :: RM.Table -> Array Synth -> Array Preset -> Array HeadSound
headSounds tbl synths lib = map one (0 .. 3)
  where
  one h =
    let
      legs = RM.liveLegsFor tbl (RM.SOdonusHead h)
      here = find (\s -> Just s.name == geodeOf legs) synths
      part = here >>= \s -> partOf s (Just h)
      firmware = here <#> \s -> if isParts s.firmware then Obsidian else s.firmware
    in
      { head: h
      , synth: here <#> _.name
      , part
      , sound: here >>= soundOn part
      , shelf: maybe { first: [], rest: [] } (\f -> if isKit f then { first: [], rest: [] } else shelf Odonus f lib) firmware
      , elsewhere: mapMaybe (\l -> if isGeode l.dest then Nothing else Just (RM.destLabel l.dest)) legs
      }
  geodeOf legs = find isGeode (map _.dest legs) >>= case _ of
    RM.DGeode d -> Just d.synth
    _ -> Nothing
  isGeode = case _ of
    RM.DGeode _ -> true
    _ -> false
  soundOn part s = case part of
    Just n -> s.parts !! (n - 1) >>= _.preset
    Nothing -> s.preset

soundModal :: forall m. Array HeadSound -> H.ComponentHTML Action Slots m
soundModal heads =
  HH.div [ style "position:fixed;inset:0;z-index:50;display:flex;align-items:center;justify-content:center" ]
    [ HH.div
        [ HE.onClick \_ -> ToggleSoundModal
        , style "position:absolute;inset:0;background:rgba(30,28,22,0.28)" ]
        []
    , HH.div
        [ style $ "position:relative;width:480px;max-width:calc(100vw - 32px);padding:16px 18px;border-radius:10px;"
            <> "background:var(--od-paper-dim);border:1px solid #a8a392;box-shadow:0 10px 30px rgba(0,0,0,0.25);font-family:Georgia,serif;color:#3f3c33" ]
        [ HH.div [ style "display:flex;align-items:baseline;justify-content:space-between;margin-bottom:4px" ]
            [ HH.span [ style $ engrave <> ";font-size:12px" ] [ HH.text "SOUND" ] ]
        , HH.div [ style "font-size:11px;opacity:0.75;margin-bottom:12px;line-height:1.35" ]
            [ HH.text "Each head plays a part of its own: four voices, a string quartet. Choose each one's sound; tweak it in Cenote." ]
        , HH.div [ style "display:flex;flex-direction:column;gap:8px;margin-bottom:14px" ] (map row heads)
        , HH.div [ style "display:flex;justify-content:space-between;align-items:center" ]
            [ if null away then HH.span_ []
              else pill "PLAY ALL HERE" ("play " <> joinWith ", " (map (roman <<< _.head) away) <> " on the odonus synth, muting their other routes") (PlayHere (map _.head away))
            , pill "DONE" "" ToggleSoundModal
            ]
        ]
    ]
  where
  away = filter (\h -> h.synth == Nothing) heads

row :: forall m. HeadSound -> H.ComponentHTML Action Slots m
row h =
  HH.div [ style "display:flex;align-items:center;gap:8px" ]
    ( [ HH.span [ style $ "width:26px;font-weight:bold;font-size:13px;color:" <> headColor h.head ] [ HH.text (roman h.head) ] ]
        <> case h.synth of
          Just synth ->
            [ chooser h
            , HH.a
                [ HP.href ("cenote.html#" <> synth <> maybe "" (\n -> "/" <> show n) h.part)
                , HP.target "cenote"
                , HP.title ("the knobs, envelopes and LFOs of " <> synth <> maybe "" (\n -> " part " <> show n) h.part <> ", in Cenote")
                , style "font-size:11px;color:#6a5a2c" ]
                [ HH.text "tweak" ]
            , HH.span [ style "flex:1;text-align:right;font-size:10px;opacity:0.6" ]
                [ HH.text (synth <> maybe "" (\n -> " \x00b7 part " <> show n) h.part) ]
            ]
          Nothing ->
            [ HH.span [ style "flex:1;font-size:11px;opacity:0.75" ]
                [ HH.text (if null h.elsewhere then "silent: no route" else "to " <> joinWith ", " h.elsewhere) ]
            , pill "PLAY HERE" "play this head on its part of the odonus synth, muting its other routes" (PlayHere [ h.head ])
            ]
    )

chooser :: forall m. HeadSound -> H.ComponentHTML Action Slots m
chooser h =
  HH.select
    [ HE.onValueChange (HeadPreset h.head)
    , style "flex:0 0 190px;font-family:Georgia,serif;font-size:12px;padding:2px 4px;background:var(--od-paper);border:1px solid #a8a392;border-radius:4px" ]
    ( (if known then [] else [ HH.option [ HP.value "", HP.selected true, HP.disabled true ] [ HH.text (maybe "—" identity h.sound) ] ])
        <> group "for Odonus" h.shelf.first
        <> group "more" h.shelf.rest
    )
  where
  names = map _.name (h.shelf.first <> h.shelf.rest)
  known = maybe false (_ `elem` names) h.sound
  group label ps =
    if null ps then []
    else [ HH.optgroup [ HP.prop (HH.PropName "label") label ]
             (map (\p -> HH.option [ HP.value p.name, HP.selected (Just p.name == h.sound) ] [ HH.text p.name ]) ps) ]

pill :: forall m. String -> String -> Action -> H.ComponentHTML Action Slots m
pill txt tip act =
  HH.button
    [ HE.onClick \_ -> act
    , HP.title tip
    , style $ "padding:3px 7px;border:1px solid #a8a392;border-radius:5px;cursor:pointer;font-family:Georgia,serif;font-size:11px;"
        <> "background:linear-gradient(var(--od-paper),var(--od-rule));color:#3f3c33" ]
    [ HH.text txt ]
