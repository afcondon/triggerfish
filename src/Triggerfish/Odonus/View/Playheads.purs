-- | PLAYHEADS panel — the extracted Fugue-Machine head bank: the 16-combination
-- | head-activation matrix and the four head strips (mute, pattern thumbnail,
-- | direction / speed / interval / offset / length knobs).
module Triggerfish.Odonus.View.Playheads (playheadsPanel, euclidBounds) where

import Prelude

import Data.Array (findIndex, mapWithIndex, range, (!!))
import Data.Int (toNumber)
import Data.Int.Bits (and, shr)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String.Common (joinWith)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Triggerfish.Ui.Euclid as Euclid
import Triggerfish.Odonus.Model as M
import Reef.Odonus (headOrderPos, unisonAll) as ROdo
import Reef.Melichthys as Melichthys
import Reef.Odonus.Voices (Rule(..), rulesOf)
import Reef.PitchSet (cardinality)
import Data.Ord (abs)
import Triggerfish.Odonus.Grid.Types (Action(..), KnobTarget(..), Slots, State)
import Triggerfish.Odonus.View.Key (outputPiece)
import Triggerfish.Odonus.Grid.Widgets (engrave, headColor, miniKnob, panelShell, rateLabel, roman, signed, style)
import Halogen.Widgets.Svg (svgAttr, svgEl)

playheadsPanel :: forall m. State -> H.ComponentHTML Action Slots m
playheadsPanel s =
  -- over a line the column is narrower and the combinations four by four:
  -- a head has less to show, and the page has the height (AC, 2026-11-16).
  -- No output piece there either: the ground and its PULL are that pass.
  panelShell s.collapsed "PLAYHEADS" "Fugue · Access" (if overLine s then "flex:0 0 268px;min-width:min-content" else "flex:0 0 400px;min-width:min-content")
    ( (if overLine s then [] else [ outputPiece s ])
        <> [ if overLine s then lineUnison s.unisonMask s.odo else phasingBlock s.unisonMask s.odo
           , HH.span [ style $ engrave <> ";font-size:9px;opacity:0.85;display:block;margin-bottom:4px" ]
               [ HH.text "COMBINATIONS" ]
           , headMatrix (if overLine s then 4 else 8) s.odo
           , headBank s
           ] )

-- | Whether the heads read a line (Melichthys) where Odonus has its grid.
-- | Then a head has no access pattern, no ring and no choice of clock: the
-- | line is read straight through on its own rhythm, and what is a head's own
-- | is its speed, its direction, its interval and when it comes in.
overLine :: State -> Boolean
overLine s = case s.odo.line of
  Just _ -> true
  Nothing -> false

-- | PHASING over a line: SPREAD and UNISON. FAN and STAGGER set offsets and
-- | loop lengths within sixteen cells, which a line does not have; the heads'
-- | distance apart is their ENTRY.
lineUnison :: forall m. Int -> M.Odonus -> H.ComponentHTML Action Slots m
lineUnison unisonMask odo =
  let
    spreadN = fromMaybe 0 (findIndex (\v -> v == map (\h -> { oct: h.spreadOct, deg: h.spreadDeg }) odo.heads) M.spreadVoicings)
    lit = unisonMask `and` 38
    lamp g =
      let on = (lit `div` g.bit) `mod` 2 == 1
      in HH.button
           [ HE.onClick \_ -> ToggleUnisonGroup g.bit
           , HP.title ((if on then "copied: " else "kept: ") <> g.tip)
           , style $ "padding:2px 5px;border:1px solid #a8a392;border-radius:4px;cursor:pointer;font-family:Georgia,serif;font-size:8px;letter-spacing:0.05em;"
               <> (if on then "background:linear-gradient(#c8a86a,#b8975a);color:#1c1a12" else "background:linear-gradient(var(--od-paper),var(--od-rule));color:#8a8473") ]
           [ HH.text g.label ]
    unisonButton h =
      HH.button
        [ HE.onClick \_ -> UnifyHeads h
        , HP.title (if lit == 0 then "nothing lit to copy" else "copy head " <> roman h <> " to every head: what is lit beside")
        , style $ "width:24px;height:19px;padding:0;border:1px solid #a8a392;border-radius:4px;cursor:pointer;"
            <> "background:linear-gradient(var(--od-paper),var(--od-rule));font-family:Georgia,serif;font-size:9px;font-weight:bold;color:" <> headColor h
            <> (if lit == 0 then ";opacity:0.4" else "") ]
        [ HH.text (roman h) ]
  in
    HH.div [ style "margin-bottom:12px;display:flex;align-items:center;gap:12px" ]
      [ miniKnob HeadSpread spreadN "#6f7f88" "SPREAD" (fromMaybe (show spreadN) (spreadNames !! spreadN))
      , HH.div [ style "display:flex;flex-direction:column;gap:5px" ]
          [ HH.span [ style $ engrave <> ";font-size:8px" ] [ HH.text "UNISON ≡ COPIES" ]
          , HH.div [ style "display:flex;gap:3px;align-items:center" ]
              ( map lamp
                  [ { label: "DIR", bit: 32, tip: "direction" }
                  , { label: "SPD", bit: 2, tip: "speed" }
                  , { label: "INT", bit: 4, tip: "interval: each head's INT and SPREAD" } ]
                  <> [ HH.span [ style "width:8px" ] [] ]
                  <> map unisonButton (range 0 3) )
          ]
      ]

-- | PHASING — the Reichian macros over all four heads at once. UNISON makes
-- | every head a copy of the one pressed; FAN spreads the offsets into a static canon (0, n, 2n, 3n);
-- | STAGGER ramps the loop lengths for metric phasing (Clapping-Music drift).
-- | FAN/STAGGER read back from head II, so they round-trip the gesture and reflect
-- | the live spread.
-- |
-- | PHASE ‹ › (rotate the whole canon a step) was dropped 2026-08-06 (AC): it
-- | overlapped FAN, which already authors the offsets, and the block was costing
-- | vertical space the panel didn't have. UNISON shrank from a full-width bar into
-- | the slot PHASE vacated, so the section is one row instead of three.
phasingBlock :: forall m. Int -> M.Odonus -> H.ComponentHTML Action Slots m
phasingBlock unisonMask odo =
  let
    fanN = maybe 0 _.offset (odo.heads !! 1)
    stagN = 16 - maybe 16 _.len (odo.heads !! 1)
    -- read SPREAD back by matching the heads' spreads against its table (a
    -- UNISON that breaks the match reads as 0, like FAN/STAGGER)
    spreadN = fromMaybe 0 (findIndex (\v -> v == map (\h -> { oct: h.spreadOct, deg: h.spreadDeg }) odo.heads) M.spreadVoicings)
  in
    HH.div [ style "margin-bottom:12px" ]
      [ HH.span [ style $ engrave <> ";font-size:9px;opacity:0.85;display:block;margin-bottom:5px" ]
          [ HH.text "PHASING" ]
      , HH.div [ style "display:flex;align-items:flex-start;justify-content:space-between;gap:8px" ]
          [ miniKnob FanOff fanN "#6f7f88" "FAN" (show fanN)
          , miniKnob StaggerLen stagN "#6f7f88" "STAGGER" (show stagN)
          , miniKnob HeadSpread spreadN "#6f7f88" "SPREAD" (fromMaybe (show spreadN) (spreadNames !! spreadN))
          -- laid out as a miniKnob is (label, 38px body, value line), so the
          -- button sits level with the knobs' centres
          -- a button a head (AC, 2026-11-15: the head you have been shaping
          -- need not be I), two by two in the one ≡ button's place
          , HH.div [ style "display:flex;flex-direction:column;align-items:center;width:52px" ]
              [ HH.span [ style $ engrave <> ";font-size:8px;margin-bottom:1px" ] [ HH.text "UNISON ≡" ]
              , HH.div [ style "height:38px;display:grid;grid-template-columns:repeat(2,22px);gap:2px;align-content:center" ]
                  (map unisonButton (range 0 3))
              ]
          ]
      , unisonGroups unisonMask
      ]

  where
  unisonButton h =
    HH.button
      [ HE.onClick \_ -> UnifyHeads h
      , HP.title (if unisonMask == 0 then "nothing lit below to copy" else "copy head " <> roman h <> " to every head: the groups lit below")
      , style $ "height:17px;padding:0;border:1px solid #a8a392;border-radius:4px;cursor:pointer;"
          <> "background:linear-gradient(var(--od-paper),var(--od-rule));font-family:Georgia,serif;font-size:9px;font-weight:bold;color:" <> headColor h
          <> (if unisonMask == 0 then ";opacity:0.4" else "") ]
      [ HH.text (roman h) ]

-- | SPREAD's eight, named under the knob (`Reef.Odonus.spreadVoicings`).
spreadNames :: Array String
spreadNames = [ "uni", "7ths", "triad", "3rds↓", "4ths", "5ths", "open", "8ves" ]

-- | What UNISON copies from the head pressed, one lamp-button a group (AC, 2026-10-14:
-- | often you want most of head I, not all of it), then ALL and NONE. Kept
-- | per browser.
unisonGroups :: forall m. Int -> H.ComponentHTML Action Slots m
unisonGroups mask =
  HH.div [ style "display:flex;align-items:center;justify-content:flex-end;gap:3px;margin-top:6px" ]
    ( [ HH.span [ style $ engrave <> ";font-size:7px;opacity:0.7;margin-right:3px" ] [ HH.text "UNISON COPIES" ] ]
        <> map group
          [ { label: "PAT", bit: 1, tip: "access pattern" }
          , { label: "DIR", bit: 32, tip: "direction" }
          , { label: "SPD", bit: 2, tip: "speed" }
          , { label: "INT", bit: 4, tip: "interval: each head's INT and SPREAD" }
          , { label: "RHY", bit: 8, tip: "Euclid, length and offset, phase realigned" }
          , { label: "CLK", bit: 16, tip: "what moves the head: steps or notes" }
          ]
        <> [ HH.span [ style "width:5px" ] []
           , setAll "ALL" ROdo.unisonAll "light every group"
           , setAll "NONE" 0 "light no group"
           ]
    )
  where
  lampStyle on =
    "padding:2px 5px;border:1px solid #a8a392;border-radius:4px;cursor:pointer;"
      <> "font-family:Georgia,serif;font-size:8px;letter-spacing:0.05em;"
      <> (if on then "background:linear-gradient(#c8a86a,#b8975a);color:#1c1a12"
                else "background:linear-gradient(var(--od-paper),var(--od-rule));color:#8a8473")
  group g =
    let on = (mask `div` g.bit) `mod` 2 == 1
    in
      HH.button
        [ HE.onClick \_ -> ToggleUnisonGroup g.bit
        , HP.title ((if on then "copied: " else "kept: ") <> g.tip)
        , style (lampStyle on) ]
        [ HH.text g.label ]
  setAll label m tip =
    HH.button
      [ HE.onClick \_ -> SetUnisonMask m, HP.title tip, style (lampStyle false <> ";color:#3f3c33") ]
      [ HH.text label ]

-- | The 16 head-activation combinations (2⁴) as a switch palette: each
-- | switch is four vertical bars (I–IV, lit when that head sounds in this
-- | combo); clicking it sets every head's mute in one move. The live combo
-- | is ringed. Cut from any group of heads to any other in a single click.
headMatrix :: forall m. Int -> M.Odonus -> H.ComponentHTML Action Slots m
headMatrix across odo =
  let cur = M.headMask odo
  in HH.div
       [ style ("display:grid;grid-template-columns:repeat(" <> show across <> ",1fr);gap:4px;margin-bottom:12px") ]
       (map (comboSwitch cur) (range 0 15))

comboSwitch :: forall m. Int -> Int -> H.ComponentHTML Action Slots m
comboSwitch cur n =
  let live = n == cur
  in HH.div
       [ HE.onClick \_ -> SetHeadMask n
       , style $ "display:flex;gap:2px;align-items:center;justify-content:center;height:18px;"
           <> "border-radius:5px;cursor:pointer;background:var(--od-strip);box-shadow:0 0 0 1px "
           <> (if live then "#3f3c33,0 0 0 2px #3f3c3355" else "#00000018")
       ]
       (map (\h -> comboBar (and (shr n h) 1 == 1) h) (range 0 3))

comboBar :: forall m. Boolean -> Int -> H.ComponentHTML Action Slots m
comboBar on h =
  HH.div
    [ style $ "width:5px;height:11px;border-radius:2px;background:"
        <> (if on then headColor h else "#46433a")
        <> (if on then ";box-shadow:0 0 4px " <> headColor h else "")
    ] []

headBank :: forall m. State -> H.ComponentHTML Action Slots m
headBank s =
  HH.div [ style "display:flex;flex-direction:column;gap:6px" ]
    (mapWithIndex (headStrip s) s.odo.heads)

-- | Odonus's Euclid limits — taken from the engine, not chosen here.
-- | `Reef.Odonus` clamps `esteps` to `maxEsteps` as it runs, so a wider ring
-- | would draw steps that never sound. Reading the constant rather than copying
-- | the number keeps the picture and the engine in lockstep by construction.
euclidBounds :: Euclid.Bounds
euclidBounds = (Euclid.boundedBy M.maxEsteps) { turns = true }

headStrip :: forall m. State -> Int -> M.Head -> H.ComponentHTML Action Slots m
headStrip s h hd =
  let
    col = headColor h
    dim = if hd.mute then "opacity:0.42;" else ""
    pat = fromMaybe { name: "?", order: [] } (M.patternLibrary !! hd.patternIx)
  in
    HH.div
      [ style $ "display:flex;flex-direction:column;gap:5px;padding:6px 10px;border-radius:8px;background:var(--od-strip);box-shadow:0 0 0 1px " <> col <> "66;" <> dim ]
      -- TOP TIER: engage/bypass in the top-left corner, then SPEED as one wide row.
      [ HH.div [ style "display:flex;align-items:center;gap:12px" ]
          [ muteBlock h hd col
          , speedRow h hd.speedIx col
          ]
      -- BOTTOM TIER, four columns centred on one line (AC, 2026-10-14: the
      -- strip wider and shorter, so the four fit the pane's height):
      -- pattern + direction · Euclid ring · INT knob · what moves the head.
      , if overLine s then lineTier s h hd col else HH.div [ style "display:flex;align-items:center;justify-content:space-between;gap:10px" ]
          [ HH.div [ style "display:flex;flex-direction:column;align-items:center;gap:4px" ]
              [ patBlock h pat col (ROdo.headOrderPos hd)
              , dirRadio h hd.direction col
              , invertBtn h hd col
              ]
          , HH.div [ style (if hd.clock == 1 then "opacity:0.35" else "") ] [ euclidCell s h hd col ]
          , HH.div [ style "display:flex;flex-direction:column;align-items:center" ]
              [ miniKnob (HeadTransp h) hd.transp col "INT" (signed hd.transp)
              , HH.span
                  [ HP.title "this head's part: its SPREAD, or its VOICES rule; INT adds to it, in semitones"
                  , style "font-family:Georgia,serif;font-style:italic;font-size:9px;color:#5d584b;height:11px;white-space:nowrap" ]
                  [ HH.text (headRole s.odo h hd) ]
              ]
          , HH.div [ style "display:flex;flex-direction:column;gap:3px;width:48px" ]
              [ clockRadio h hd.clock col, restartBtn h hd col ]
          ]
      ]

-- | A head's lower tier over a line: direction and inversion, when it comes
-- | in, and its interval.
lineTier :: forall m. State -> Int -> M.Head -> String -> H.ComponentHTML Action Slots m
lineTier s h hd col =
  let
    entry = fromMaybe 0 (s.odo.line >>= \l -> l.entries !! h)
    bars = (if entry / 2 > 0 || entry == 0 then show (entry / 2) else "") <> (if entry `mod` 2 == 1 then "½" else "")
    waits = Melichthys.waiting s.odo hd
  in
    HH.div [ style "display:flex;align-items:center;justify-content:space-between;gap:10px" ]
      [ HH.div [ style "display:flex;flex-direction:column;align-items:center;gap:4px" ]
          [ dirRadio h hd.direction col, invertBtn h hd col ]
      , HH.div
          [ HP.title "when this head comes in: bars after the heads start from the top (FROM THE TOP, or a new line)"
          , style "display:flex;flex-direction:column;align-items:center" ]
          [ miniKnob (HeadEntry h) entry col "ENTRY" (bars <> if entry == 2 then " bar" else " bars")
          , HH.span [ style "font-family:Georgia,serif;font-style:italic;font-size:9px;color:#5d584b;height:11px;white-space:nowrap" ]
              [ HH.text (if waits && not hd.mute then "waiting" else "") ]
          ]
      , HH.div [ style "display:flex;flex-direction:column;align-items:center" ]
          [ miniKnob (HeadTransp h) hd.transp col "INT" (signed hd.transp)
          , HH.span
              [ HP.title "this head's part: its SPREAD, or its VOICES rule; INT adds to it, in semitones"
              , style "font-family:Georgia,serif;font-style:italic;font-size:9px;color:#5d584b;height:11px;white-space:nowrap" ]
              [ HH.text (headRole s.odo h hd) ]
          ]
      ]

-- | What sets this head's pitch, beside INT: its VOICES rule when a strategy
-- | is on and the head is not on its melody, else its SPREAD as an interval
-- | from the tune (named as intervals in a seven-note scale, as steps in any
-- | other). Blank for a head on the tune itself.
headRole :: M.Odonus -> Int -> M.Head -> String
headRole odo h hd = case rule of
  Voice k -> "voice " <> show k
  Lead n -> "lead " <> signed n
  Melody -> spreadName (cardinality (M.effectivePitchSet odo)) hd.spreadOct hd.spreadDeg
  where
  rule = maybe Melody (\v -> fromMaybe Melody (rulesOf v !! h)) odo.voices

spreadName :: Int -> Int -> Int -> String
spreadName card oct deg
  | oct == 0 && deg == 0 = ""
  | card == 7 =
      let
        n = oct * 7 + deg
        sign = if n < 0 then "−" else "+"
        size = abs n + 1
        name = case size of
          8 -> "8ve"
          15 -> "2 8ves"
          22 -> "3 8ves"
          _ -> show size <> ordinal size
      in sign <> name
  | otherwise =
      let
        octs = if oct == 0 then [] else [ signed oct <> " 8ve" ]
        steps = if deg == 0 then [] else [ signed deg <> " st" ]
      in joinWith " " (octs <> steps)

ordinal :: Int -> String
ordinal k = case k `mod` 10, k `mod` 100 of
  _, 11 -> "th"
  _, 12 -> "th"
  _, 13 -> "th"
  1, _ -> "st"
  2, _ -> "nd"
  3, _ -> "rd"
  _, _ -> "th"

-- | The head's Euclidean gate E(pulses, steps), drawn by the shared control
-- | (`Triggerfish.Ui.Euclid`) — the same instrument as Selene's POLYEUCLID slots.
-- | Click selects the ring, arrows then edit it: ←/→ steps (n), ↑/↓ pulses (k),
-- | shift-↑/↓ four pulses at a time, shift-←/→ turn the ring. This replaced four corner ± clickers, which
-- | were four targets for what is really two axes.
euclidCell :: forall m. State -> Int -> M.Head -> String -> H.ComponentHTML Action Slots m
euclidCell s h hd col =
  Euclid.cell (euclidStyle col) euclidChrome
    { selected: s.selEuclid == Just h
    , onSelect: SelectEuclid h
    , onKey: EuclidKey
    , onBlur: DeselectEuclid h
    }
    -- the step of the ring last ticked (`etick` is the next one)
    (Just (hd.etick - 1 + max 1 hd.esteps))
    { beats: hd.pulses, steps: hd.esteps, rotation: hd.rotation }

-- | Odonus's dressing for the shared ring: the voice's own colour, the live step
-- | outlined in ink, sized to the voice strip.
euclidStyle :: String -> Euclid.Style
euclidStyle col = Euclid.defaultStyle
  { size = 72.0, inset = 10.0, dotOn = 4.0, dotOff = 2.6
  , fill = col, ink = "#3f3c33", fontSize = 12.5, stretch = false
  }

-- | The selection box, tuned for the `#cbc6b6` voice strip rather than Selene's
-- | white slot row.
euclidChrome :: Euclid.Chrome
euclidChrome =
  { idle: "background:transparent;border:1px solid transparent;"
  , active: "background:#ffffff44;border:1px solid #3f3c33;"
  }

-- | SPEED as a single wide radio row across the top of the strip: the head's
-- | ratio of Odonus's CLOCK, ÷4 to ×4, the live one lit.
speedRow :: forall m. Int -> Int -> String -> H.ComponentHTML Action Slots m
speedRow h cur col =
  HH.div [ style "flex:1;display:flex;flex-wrap:wrap;gap:3px" ]
    (mapWithIndex (speedChip h cur col) M.speedTable)

speedChip :: forall m. Int -> Int -> String -> Int -> Number -> H.ComponentHTML Action Slots m
speedChip h cur col ix val =
  let active = ix == cur
  in HH.button
       [ HE.onClick \_ -> SetHeadSpeed h ix
       , style $ "flex:1 1 auto;min-width:26px;padding:4px 0;border:1px solid #a8a392;border-radius:4px;"
           <> "cursor:pointer;line-height:1;font-family:'SF Mono',Menlo,monospace;font-size:10px;color:"
           <> (if active then "#1c1a12" else "#6a6456")
           <> ";background:" <> (if active then "linear-gradient(" <> col <> "," <> col <> ")"
                                 else "linear-gradient(var(--od-paper),var(--od-rule))") ]
       [ HH.text (rateLabel val) ]

-- | Direction as a three-way radio under the pattern thumbnail (→ forward,
-- | ← backward, ↔ pendulum) — frees the knob row, and reads at a glance.
dirRadio :: forall m. Int -> Int -> String -> H.ComponentHTML Action Slots m
dirRadio h cur col =
  HH.div [ style "display:flex;gap:3px;width:54px" ]
    (map (\d -> dirBtn (dirGlyph d) (cur == d) col (SetHeadDir h d)) [ 0, 1, 2 ])

-- | What moves the head on: its steps (the Euclidean ring above), or its
-- | notes' lengths, holding each cell for that cell's dur (the ring dims, as
-- | it is not used then).
clockRadio :: forall m. Int -> Int -> String -> H.ComponentHTML Action Slots m
clockRadio h cur col =
  HH.div
    [ style "display:flex;flex-direction:column;gap:3px"
    , HP.title "what moves this head on: its steps (the ring), or its notes' lengths (each cell held for its dur)" ]
    [ dirBtn "steps" (cur == 0) col (SetHeadClock h 0)
    , dirBtn "notes" (cur == 1) col (SetHeadClock h 1)
    ]

-- | Whether the pattern starts again at each turn of the ring, so E(5,8)
-- | is a five-note figure repeating with its rhythm. The step clock's alone:
-- | dimmed, like the ring, when the notes' lengths move the head.
restartBtn :: forall m. Int -> M.Head -> String -> H.ComponentHTML Action Slots m
restartBtn h hd col =
  HH.div
    [ style (if hd.clock == 1 then "opacity:0.35;display:flex" else "display:flex")
    , HP.title "restart the pattern at each turn of the ring: E(5,8) plays a five-note figure, again and again" ]
    [ dirBtn "↺ ring" hd.restart col (SetHeadRestart h (not hd.restart)) ]

-- | The melody upside down, in scale degrees, mirrored on the first cell of
-- | the head's loop: with ← it is the retrograde inversion.
invertBtn :: forall m. Int -> M.Head -> String -> H.ComponentHTML Action Slots m
invertBtn h hd col =
  HH.div
    [ style "display:flex;width:54px"
    , HP.title "invert: the melody upside down in the scale, mirrored on the loop's first note (with ←, the retrograde inversion)" ]
    [ dirBtn "⇅ inv" hd.invert col (SetHeadInvert h (not hd.invert)) ]

dirGlyph :: Int -> String
dirGlyph = case _ of
  0 -> "→"
  1 -> "←"
  _ -> "↔"

dirBtn :: forall m. String -> Boolean -> String -> Action -> H.ComponentHTML Action Slots m
dirBtn glyph active col act =
  HH.button
    [ HE.onClick \_ -> act
    , style $ "flex:1;padding:2px 0;border:1px solid #a8a392;border-radius:4px;cursor:pointer;line-height:1;"
        <> "font-size:11px;color:" <> (if active then "#1c1a12" else "#6a6456")
        <> ";background:" <> (if active then "linear-gradient(" <> col <> "," <> col <> ")" else "linear-gradient(var(--od-paper),var(--od-rule))") ]
    [ HH.text glyph ]

muteBlock :: forall m. Int -> M.Head -> String -> H.ComponentHTML Action Slots m
muteBlock h hd col =
  HH.div
    [ HE.onClick \_ -> ToggleHeadMute h
    , style "display:flex;flex-direction:column;align-items:center;width:28px;cursor:pointer"
    ]
    [ HH.div
        [ style $ "width:11px;height:11px;border-radius:50%;background:"
            <> (if hd.mute then "#46433a" else col)
            <> (if hd.mute then "" else ";box-shadow:0 0 6px " <> col)
        ] []
    , HH.span [ style $ engrave <> ";font-size:11px;margin-top:2px;color:" <> col ] [ HH.text (roman h) ]
    ]

patBlock :: forall m. Int -> M.Pattern -> String -> Int -> H.ComponentHTML Action Slots m
patBlock h pat col seqPos =
  HH.div
    [ HE.onClick \_ -> CyclePattern h
    , style "display:flex;flex-direction:column;align-items:center;cursor:pointer;width:54px"
    ]
    [ patternThumb pat col seqPos
    , HH.span [ style $ engrave <> ";font-size:8px;margin-top:1px" ] [ HH.text pat.name ]
    ]

patternThumb :: forall m. M.Pattern -> String -> Int -> H.ComponentHTML Action Slots m
patternThumb pat color seqPos =
  let
    st = 11.0
    pd = 5.0
    cx g = pd + toNumber (g `mod` 4) * st + st / 2.0
    cy g = pd + toNumber (g / 4) * st + st / 2.0
    pts = joinWith " " (map (\g -> show (cx g) <> "," <> show (cy g)) pat.order)
    g0 = fromMaybe 0 (pat.order !! 0)
    gc = fromMaybe 0 (pat.order !! seqPos)
    gline i =
      [ svgEl "line"
          [ svgAttr "x1" (show (pd + toNumber i * st)), svgAttr "y1" (show pd)
          , svgAttr "x2" (show (pd + toNumber i * st)), svgAttr "y2" (show (pd + 4.0 * st))
          , svgAttr "stroke" "#0000001a", svgAttr "stroke-width" "0.5" ] []
      , svgEl "line"
          [ svgAttr "x1" (show pd), svgAttr "y1" (show (pd + toNumber i * st))
          , svgAttr "x2" (show (pd + 4.0 * st)), svgAttr "y2" (show (pd + toNumber i * st))
          , svgAttr "stroke" "#0000001a", svgAttr "stroke-width" "0.5" ] []
      ]
  in
    svgEl "svg" [ svgAttr "viewBox" "0 0 54 54", svgAttr "width" "40", svgAttr "height" "40" ]
      ( gline 0 <> gline 1 <> gline 2 <> gline 3 <> gline 4
          <>
            [ svgEl "polyline"
                [ svgAttr "points" pts, svgAttr "fill" "none", svgAttr "stroke" color
                , svgAttr "stroke-width" "1.4", svgAttr "stroke-linejoin" "round"
                , svgAttr "stroke-linecap" "round", svgAttr "opacity" "0.9" ] []
            , svgEl "circle"
                [ svgAttr "cx" (show (cx g0)), svgAttr "cy" (show (cy g0))
                , svgAttr "r" "2", svgAttr "fill" "none", svgAttr "stroke" "#3a362c", svgAttr "stroke-width" "1" ] []
            , svgEl "circle"
                [ svgAttr "cx" (show (cx gc)), svgAttr "cy" (show (cy gc))
                , svgAttr "r" "2.6", svgAttr "fill" color ] []
            ]
      )
