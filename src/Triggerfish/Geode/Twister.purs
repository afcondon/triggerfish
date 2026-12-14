-- | Cenote on a Midifighter Twister: a synth's knobs under the hand, each
-- | with its jack.
-- |
-- | Layer 3 (the device's bank 4): Odonus keeps banks 1 and 2, Selene bank 3,
-- | so every page can be open at once. The device is Helm's (`Helm.Twister`);
-- | this is the binding, pure, as Selene's is (`Triggerfish.Selene.Twister`),
-- | and the page only carries it out.
-- |
-- | ## One encoder, one knob, three things it sets
-- |
-- | The sixteen encoders are the current chamber's first sixteen knobs, in
-- | the order the chamber lists them (on the panel first, then beyond it).
-- | Each is in one of three modes, and a push steps it on:
-- |
-- | - **value**: turning sets the knob itself;
-- | - **amount**: turning sets how far its jack moves it. An envelope's is an
-- |   attenuator, 0 to 1, the ring filling from the left; an LFO's an
-- |   attenuverter, -1 to 1, nothing at the top (AC, 2026-12-13). Skipped
-- |   while nothing is patched in;
-- | - **source**: turning picks what is patched in: nothing, Env 1, Env 2,
-- |   LFO 1, LFO 2, in five bands around the ring.
-- |
-- | Push-and-turn would have been the obvious gesture, and the hardware
-- | refuses it: an encoder cannot be pushed without turning it, so Helm's
-- | guard (`Helm.Twister.Guard`) deafens an encoder while it is down.
-- |
-- | The colour is the source (dark teal for none), dim in value mode and
-- | full in the other two, so which encoders are modulated and which are
-- | being set reads from across the table.
-- |
-- | ## Rings are painted from the model
-- |
-- | As on Selene, with its one exception: an encoder whose last reported
-- | position already means the value is left alone, so a slow hand on a
-- | stepped knob is not snapped back on every click.
module Triggerfish.Geode.Twister
  ( layer
  , Mode(..)
  , Act(..)
  , Control
  , knobs
  , surface
  , Look
  , Write(..)
  , paint
  , modeLabel
  ) where

import Prelude

import Data.Array (catMaybes, concatMap, filter, findIndex, length, mapWithIndex, partition, take, (!!))
import Data.Array as Array
import Data.Int (round, toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Ord (abs)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Helm.Twister as HT
import Triggerfish.Geode as Geode
import Triggerfish.Geode.Modulation (Jack, Source(..))
import Triggerfish.Geode.Panels (Kind(..), ParamSpec, Panels, paramsOf)
import Triggerfish.Geode.Rack (SynthEdit(..))
import Triggerfish.Geode.Synth (Synth)

-- | The device layer Cenote owns.
layer :: Int
layer = 3

data Mode = Value | Amount | Choose

derive instance Eq Mode

modeLabel :: Mode -> String
modeLabel = case _ of
  Value -> "value"
  Amount -> "amount"
  Choose -> "source"

-- | What a gesture asks the page to do.
data Act
  = Edit SynthEdit
  | SetMode Int Mode

-- | One encoder: where its ring should sit, its colour and brightness,
-- | whether a device position already says its value, and what turning or
-- | pushing it does.
type Control =
  { pos :: Int
  , hue :: Int
  , bright :: Int
  , means :: Int -> Boolean
  , turn :: Int -> Array Act
  , press :: Array Act
  }

-- | The knobs a synth puts under the encoders: its continuous params, on
-- | the panel first, less those the host drives, at most sixteen. A sound
-- | that tweens has its `tween` straight after the panel, where the hand
-- | finds it.
knobs :: Panels -> Synth -> Array ParamSpec
knobs panels s =
  let
    owned = Geode.hostOwned s.firmware
    ps = filter (\p -> p.kind == Knob && not (p.name `Array.elem` owned)) (paramsOf s.firmware panels)
    split = partition _.panel ps
    tweenFirst = case s.tween of
      Just _ -> partition (\p -> p.name == "tween") split.no
      Nothing -> { yes: [], no: split.no }
  in
    take HT.encodersPerLayer (split.yes <> tweenFirst.yes <> tweenFirst.no)

-- | The sixteen encoders for a synth, given each encoder's mode.
surface :: Panels -> Map Int Mode -> Synth -> Array (Maybe Control)
surface panels modes s =
  let ks = knobs panels s
  in Array.range 0 (HT.encodersPerLayer - 1) <#> \i -> ks !! i <#> control i
  where
  control i p =
    let
      jack = Object.lookup p.name s.mod.jacks
      mode = case fromMaybe Value (Map.lookup i modes) of
        -- nothing patched in: no amount to set
        Amount | not (isJust jack) -> Value
        m -> m
      next = case mode of
        Value -> if isJust jack then Amount else Choose
        Amount -> Choose
        Choose -> Value
      hue = maybe none (hueOf <<< _.source) jack
      bright = if mode == Value then 8 else 30
      press = [ SetMode i next ]
    in
      case mode of
        Value ->
          let
            value = fromMaybe ((p.min + p.max) / 2.0) (Object.lookup p.name s.patch)
            pos = toPos p value
          in
            { pos, hue, bright, press
            , means: \v -> abs (v - pos) <= 1
            , turn: \v -> [ Edit (SetParam s.name p.name (fromPos p v)) ]
            }
        Amount ->
          let
            j = fromMaybe { source: FromEnvelope 0, amount: 0.0 } jack
            pos = amountPos j
          in
            { pos, hue, bright, press
            , means: \v -> abs (v - pos) <= 1
            , turn: \v -> [ Edit (SetJack s.name p.name (Just (j { amount = posAmount j.source v }))) ]
            }
        Choose ->
          let
            here = maybe 0 (\j -> fromMaybe 0 (map (_ + 1) (findIndex (_ == j.source) choices))) jack
          in
            { pos: bandCentre here, hue, bright, press
            , means: \v -> band v == here
            , turn: \v ->
                let b = band v
                in if b == here then []
                   else [ Edit (SetJack s.name p.name (choices !! (b - 1) <#> \src -> fitAmount src { source: src, amount: maybe 0.5 _.amount jack })) ]
            }

-- | The sources a jack can take, in the order the ring offers them.
choices :: Array Source
choices = [ FromEnvelope 0, FromEnvelope 1, FromLfo 0, FromLfo 1 ]

bands :: Int
bands = length choices + 1

band :: Int -> Int
band v = min (bands - 1) ((v * bands) / 128)

bandCentre :: Int -> Int
bandCentre b = ((2 * b + 1) * 128) / (2 * bands)

-- | An envelope's jack is an attenuator: carried over from an LFO, its
-- | amount keeps its size and loses its sign.
fitAmount :: Source -> Jack -> Jack
fitAmount src j = case src of
  FromEnvelope _ -> j { amount = abs j.amount }
  FromLfo _ -> j

amountPos :: Jack -> Int
amountPos j = case j.source of
  FromEnvelope _ -> round (clamp 0.0 1.0 j.amount * 127.0)
  FromLfo _ -> round ((clamp (-1.0) 1.0 j.amount + 1.0) * 63.5)

posAmount :: Source -> Int -> Number
posAmount src v = case src of
  FromEnvelope _ -> toNumber v / 127.0
  -- 63 and 64 both read as nothing, so the middle is easy to find by hand
  FromLfo _ -> if v == 63 || v == 64 then 0.0 else clamp (-1.0) 1.0 (toNumber v / 63.5 - 1.0)

toPos :: ParamSpec -> Number -> Int
toPos p v = if p.max <= p.min then 0 else round (127.0 * (clamp p.min p.max v - p.min) / (p.max - p.min))

fromPos :: ParamSpec -> Int -> Number
fromPos p v =
  let
    x = p.min + (p.max - p.min) * toNumber v / 127.0
    stepped = if p.step > 0.0 then p.min + toNumber (round ((x - p.min) / p.step)) * p.step else x
  in
    clamp p.min p.max stepped

-- Colours: PWYF's wheel positions, as Selene uses them.
none :: Int
none = 30

hueOf :: Source -> Int
hueOf = case _ of
  FromEnvelope 0 -> 68
  FromEnvelope _ -> 58
  FromLfo 0 -> 12
  FromLfo _ -> 100

-- ---------------------------------------------------------------------------
-- Paint
-- ---------------------------------------------------------------------------

type Look = Maybe { pos :: Int, hue :: Int, bright :: Int }

data Write
  = Ring HT.Knob Int
  | Colour HT.Knob Int
  | Bright HT.Knob Int Int

-- | The writes this frame needs, and the looks they leave, keyed by encoder
-- | index. `heard` is the device's last reported position, `lit` what was
-- | last written; an encoder with no entry in `lit` is unknown, and written.
paint
  :: Array (Maybe Control)
  -> { heard :: Map Int Int, lit :: Map Int Look }
  -> { writes :: Array Write, lit :: Map Int Look }
paint controls st =
  { writes: concatMap _.writes changed
  , lit: Map.union (Map.fromFoldable (map (\c -> Tuple c.i c.look) changed)) st.lit
  }
  where
  changed = catMaybes (mapWithIndex one controls)
  one i c =
    let
      k = { layer, index: i }
      want = c <#> \ctl ->
        { pos: case Map.lookup i st.heard of
            Just p | ctl.means p -> p
            _ -> ctl.pos
        , hue: ctl.hue
        , bright: ctl.bright
        }
      before = Map.lookup i st.lit
    in
      if before == Just want then Nothing
      else Just { i, look: want, writes: diff k before want }
  diff k before now = case before, now of
    _, Nothing -> [ Bright k 0 0, Ring k 0, Colour k 0 ]
    Just (Just w), Just n ->
      (if w.pos /= n.pos then [ Ring k n.pos ] else [])
        <> (if w.hue /= n.hue then [ Colour k n.hue ] else [])
        <> (if w.bright /= n.bright then [ Bright k 30 n.bright ] else [])
    _, Just n -> [ Bright k 30 n.bright, Ring k n.pos, Colour k n.hue ]
