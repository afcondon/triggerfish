-- | **Tweening an Obsidian sound into another** (AC, 2026-12-14).
-- |
-- | A sound can name a second preset to tween to, and its `tween` knob (0 to
-- | 1, a knob like any other, so an LFO or an envelope can move it) says how
-- | far. Two layers do it:
-- |
-- | - **Triggerfish blends the knobs.** Harmonics, timbre, morph, decay, fold
-- |   and detune each go to their in-between value at `tween`. One voice keeps
-- |   playing, so the in-between is a real sound, and it costs nothing.
-- | - **geode-web crossfades the voices** when the two sounds' FM voices
-- |   (`bank`, `slot`) differ, which no knob can reach: the target's voice is
-- |   set as `bank_b`/`slot_b`, and `tween` crossfades to it at equal power
-- |   (geode-web `a1274ed`, INTERFACE.md "The tween"). With the same voice at
-- |   both ends there is no second voice, and it costs nothing more.
-- |
-- | Both ends are exact: at 0 the sound is itself, at 1 the target. Only the
-- | sound tweens; the part's own LFOs and envelopes stay its own.
module Triggerfish.Geode.Tween
  ( TweenTo
  , continuous
  , engineOwned
  , knobDefault
  , blend
  , effective
  , moving
  , Voice
  , obsidianVoice
  ) where

import Prelude

import Data.Array as Array
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object

-- | The sound to tween to: a preset's name and its patch as it was when
-- | chosen, so every page that plays the synth hears the same target.
type TweenTo = { name :: String, patch :: Object Number }

-- | The knobs that blend.
continuous :: Array String
continuous = [ "harmonics", "timbre", "morph", "decay", "fold", "detune" ]

-- | Set by the tween, never by hand: the target's voice.
engineOwned :: Array String
engineOwned = [ "bank_b", "slot_b" ]

-- | A knob's value where a patch leaves it unset: the firmware's own
-- | (geode-web `wrappers/obsidian_panel.h`, `Defaults`; the rest start at 0).
knobDefault :: String -> Number
knobDefault = case _ of
  "harmonics" -> 1.5 / 16.0
  "timbre" -> 0.5
  "decay" -> 0.5
  _ -> 0.0

-- | An FM voice: its bank (0 green, 1 red, 2 orange, 3 yellow) and slot.
type Voice = { bank :: Int, slot :: Int }

-- | A patch's voice, or the given one where it sets none.
obsidianVoice :: Voice -> Object Number -> Voice
obsidianVoice def p =
  { bank: maybe def.bank round (Object.lookup "bank" p)
  , slot: maybe def.slot round (Object.lookup "slot" p)
  }

-- | The knobs at `t` of the way from one patch to another.
blend :: Number -> Object Number -> Object Number -> Object Number
blend t a b = Object.fromFoldable (continuous <#> \k -> Tuple k (lerp (valueOf a k) (valueOf b k)))
  where
  lerp x y = x + (y - x) * clamp 0.0 1.0 t

valueOf :: Object Number -> String -> Number
valueOf p k = fromMaybe (knobDefault k) (Object.lookup k p)

-- | The patch the module is set to: the sound's own, with, when it tweens, its
-- | knobs blended at its `tween` and the target's voice as the second voice
-- | (none when the voices are the same). `def` is where the module's voice
-- | starts when the patch sets none.
effective :: Voice -> Object Number -> Maybe TweenTo -> Object Number
effective def a = case _ of
  Nothing -> a
  Just to ->
    let
      t = fromMaybe 0.0 (Object.lookup "tween" a)
      vb = obsidianVoice def to.patch
      second =
        if obsidianVoice def a == vb then [ Tuple "bank_b" 0.0 ]
        else [ Tuple "bank_b" (toNumber (vb.bank + 1)), Tuple "slot_b" (toNumber vb.slot) ]
    in Object.union (Object.fromFoldable second) (Object.union (blend t a to.patch) a)

-- | The knobs a moving `tween` moves: those that differ between the two.
moving :: Object Number -> TweenTo -> Array String
moving a to = Array.filter (\k -> valueOf a k /= valueOf to.patch k) continuous
