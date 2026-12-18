-- | Triggerfish.Balistes.Widgets — the Balistes-shared HTML toolkit: the
-- | button/stepper primitives, the SVG helpers (`svgRect`, `laneHead`) and the
-- | lane colours. The `Balistes.View.*` modules render from these, so the
-- | look stays consistent and the view modules stay small.
-- |
-- | The low-level `style`/`svgEl`/`svgAttr`/`engrave` primitives still come from
-- | `Odonus.Grid.Widgets` (the cross-instrument shared kit) — promoting those to a
-- | neutral `Triggerfish.Ui` is a separate, app-wide job. Mirrors the role
-- | `Odonus.Grid.Widgets` plays for Odonus's own view modules.
module Triggerfish.Balistes.Widgets
  ( stepBtn
  , armBtn
  , svgRect
  , laneHead
  , concatMap'
  , laneColor
  ) where

import Prelude

import Data.Array (concatMap)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Triggerfish.Ui.Style (style)
import Halogen.Widgets.Svg (svgAttr, svgEl, svgOn)
import Triggerfish.Balistes.Types (Action(..))

-- A small square stepper button (− / +).
stepBtn :: forall m. String -> Action -> H.ComponentHTML Action () m
stepBtn label act =
  HH.button
    [ HE.onClick \_ -> act
    , style $ "width:18px;height:18px;border:1px solid #a8a392;border-radius:4px;cursor:pointer;"
        <> "font-family:'SF Mono',Menlo,monospace;font-size:11px;color:#3f3c33;background:#efece1;"
        <> "display:flex;align-items:center;justify-content:center;padding:0" ]
    [ HH.text label ]

-- A small arm/toggle button (brass when active).
armBtn :: forall m. String -> Boolean -> Action -> H.ComponentHTML Action () m
armBtn label active act =
  HH.button
    [ HE.onClick \_ -> act
    , style $ "padding:4px 11px;border:1px solid #a8a392;border-radius:5px;cursor:pointer;"
        <> "font-family:'SF Mono',Menlo,monospace;font-size:9px;letter-spacing:0.06em;"
        <> (if active then "color:#1c1a12;background:linear-gradient(#c8a86a,#b8975a)"
            else "color:#3f3c33;background:linear-gradient(#efece1,#ddd9cb)") ]
    [ HH.text label ]

-- A filled, rounded SVG rect — the cell primitive shared by the fixed grid.
svgRect :: forall w i. Number -> Number -> Number -> Number -> String -> Number -> HH.HTML w i
svgRect x0 y0 wid hgt c op =
  svgEl "rect"
    [ svgAttr "x" (show x0), svgAttr "y" (show y0)
    , svgAttr "width" (show wid), svgAttr "height" (show hgt), svgAttr "rx" "2"
    , svgAttr "fill" c, svgAttr "fill-opacity" (show op) ] []

-- | A lane's head in the gutter: its drum and its number (lanes 1..16, as the
-- | routing window numbers them; which note an instrument hears is set there),
-- | on a faint button that plays one hit of `lane` where the routing sends it,
-- | so a drum can be heard before it is programmed (AC, 2026-10-13).
-- |
-- | Its M (AC, 2026-10-14) sends `onMute`: the lane's mute, or with the fill
-- | on, the fill's mute of the lane. Lit in
-- | `muteColor` while `muted`.
laneHead
  :: forall m
   . { top :: Number, height :: Number, width :: Number, lane :: Int, name :: String, number :: String, color :: String, opacity :: String
     , onMute :: Action, muted :: Boolean, muteColor :: String }
  -> Array (H.ComponentHTML Action () m)
laneHead h =
  [ svgEl "rect"
      [ svgAttr "x" "1", svgAttr "y" (show (h.top + 2.0))
      , svgAttr "width" (show (h.width - 4.0)), svgAttr "height" (show (h.height - 4.0)), svgAttr "rx" "3"
      , svgAttr "fill" h.color, svgAttr "fill-opacity" "0.07"
      , svgAttr "stroke" h.color, svgAttr "stroke-opacity" "0.25", svgAttr "stroke-width" "0.6"
      , svgAttr "style" "cursor:pointer"
      , svgOn "click" \_ -> HearLane h.lane ]
      [ svgEl "title" [] [ HH.text ("Hear " <> h.name <> ", lane " <> h.number) ] ]
  , svgEl "text"
      [ svgAttr "x" "4", svgAttr "y" (show (h.top + 12.0))
      , svgAttr "fill" h.color, svgAttr "fill-opacity" h.opacity, svgAttr "style" "pointer-events:none"
      , svgAttr "font-size" "9", svgAttr "font-weight" "bold", svgAttr "font-family" "Georgia,serif" ]
      [ HH.text h.name ]
  , svgEl "text"
      [ svgAttr "x" "4", svgAttr "y" (show (h.top + 23.0))
      , svgAttr "fill" "#3f3c33", svgAttr "fill-opacity" "0.55"
      , svgAttr "font-size" "8.5", svgAttr "font-family" "'SF Mono',Menlo,monospace"
      , svgAttr "style" "pointer-events:none" ]
      [ HH.text (h.number <> " ▸") ]
  , svgEl "rect"
      [ svgAttr "x" (show (h.width - 14.0)), svgAttr "y" (show (h.top + 4.5)), svgAttr "width" "9", svgAttr "height" "9", svgAttr "rx" "1.5"
      , svgAttr "fill" (if h.muted then h.muteColor else "#efece1"), svgAttr "stroke" "#3f3c33", svgAttr "stroke-opacity" "0.35", svgAttr "stroke-width" "0.5"
      , svgAttr "style" "cursor:pointer"
      , svgOn "click" \_ -> h.onMute ]
      [ svgEl "title" [] [ HH.text ((if h.muted then "Unmute " else "Mute ") <> h.name) ] ]
  , svgEl "text"
      [ svgAttr "x" (show (h.width - 9.5)), svgAttr "y" (show (h.top + 11.6)), svgAttr "text-anchor" "middle"
      , svgAttr "fill" (if h.muted then "#f4f1e8" else "#3f3c33"), svgAttr "fill-opacity" (if h.muted then "1" else "0.6")
      , svgAttr "font-size" "6.5", svgAttr "font-weight" "bold", svgAttr "font-family" "'SF Mono',Menlo,monospace"
      , svgAttr "style" "pointer-events:none" ]
      [ HH.text "M" ]
  ]

-- Flipped concatMap so the call sites read `range … `concatMap'` \i -> …`.
concatMap' :: forall a b. Array a -> (a -> Array b) -> Array b
concatMap' xs f = concatMap f xs

-- ---------------------------------------------------------------------------
-- Voice colours
-- ---------------------------------------------------------------------------

-- | Per-lane colour for a fixed rhythm's 16-lane kit, grouped by voice family
-- | (kick/snare warm, hats cool, toms brown, cymbals gold, perc violet).
laneColor :: Int -> String
laneColor = case _ of
  0 -> "#b04a2f"   -- BD
  1 -> "#5f7d3f"   -- SD
  2 -> "#a86a2f"   -- CP
  3 -> "#8a6a4a"   -- RS
  4 -> "#3f6f8a"   -- CH
  5 -> "#4f7f9a"   -- PH
  6 -> "#2f8a8a"   -- OH
  7 -> "#7a5a3a"   -- LT
  8 -> "#8a6a44"   -- MT
  9 -> "#9a7a4a"   -- HT
  10 -> "#9a7d3a"  -- RD
  11 -> "#aa8d4a"  -- RB
  12 -> "#b58a3a"  -- CR
  13 -> "#6a5f8a"  -- CW
  14 -> "#7a6f9a"  -- TB
  _ -> "#8a7faa"   -- SH
