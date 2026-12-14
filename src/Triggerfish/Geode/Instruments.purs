-- | **Each machine's own synth**: what Odonus, Vetula and Balistes sound
-- | like out of the box, with nothing routed by hand (AC, 2026-12-14).
-- |
-- | - Odonus: one `obsidian-parts` synth, a part per head, so the four heads
-- |   are four mono voices, a string quartet; its four outputs are the
-- |   mixer's odonus 1-4.
-- | - Vetula: Opal, Rings' string machine with a voice and an envelope for
-- |   every note, for chords and previews (AC, 2026-12-14: "Vetula just gets
-- |   Opal as its synth and that's that").
-- | - Balistes: the sixteen-pad kit.
-- |
-- | The synths are named for the machines, so the mixer and the routing
-- | table read as instruments. They are the synths a browser starts with,
-- | and a machine's page adds its own when it is asked to play here and the
-- | browser has synths of its own already (`ensure`).
-- |
-- | Which presets a machine's sound chooser shows first is its shelf: pads
-- | for Vetula, the rest of Obsidian for Odonus.
module Triggerfish.Geode.Instruments
  ( Machine(..)
  , machineName
  , synthFor
  , defaults
  , load
  , ensure
  , Shelf
  , shelf
  , useSound
  , partOf
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..))
import Data.String as String
import Effect (Effect)
import Triggerfish.Geode.Firmware (Firmware(..), isParts)
import Triggerfish.Geode.Parts as Parts
import Triggerfish.Geode.Presets (Preset, Sound)
import Triggerfish.Geode.Presets as Presets
import Triggerfish.Geode.Synth (Synth)
import Triggerfish.Geode.Synth as Synth

-- | Melichthys is Odonus's other flavour: its heads are Odonus's synth, and
-- | this is the strings it holds the ground's chords on.
data Machine = Odonus | Vetula | Balistes | Melichthys

derive instance Eq Machine

-- | Its synth's name, which routes store as `geode:<name>`.
machineName :: Machine -> String
machineName = case _ of
  Odonus -> "odonus"
  Vetula -> "vetula"
  Balistes -> "balistes"
  Melichthys -> "melichthys"

-- | The sound Vetula starts on.
vetulaSound :: String
vetulaSound = "strings"

synthFor :: Machine -> Synth
synthFor m = case m of
  Odonus -> Synth.newSynth (machineName m) ObsidianParts
  Balistes -> Synth.newSynth (machineName m) ObsidianKit
  Vetula -> opalOn vetulaSound
  -- the ground's chords, held under the heads
  Melichthys -> opalOn "low strings"
  where
  opalOn name =
    let s = Synth.newSynth (machineName m) Opal
    in maybe s (\p -> onSound (Presets.presetSound p) s) (Presets.lookup Opal name Presets.defaults)

defaults :: Array Synth
defaults = map synthFor [ Odonus, Vetula, Balistes, Melichthys ]

-- | The stored synths, or the machines' own when none are stored.
load :: Effect (Array Synth)
load = Synth.loadOr defaults

-- | The synths with the machine's own among them: added if no synth has its
-- | name, left alone if one does (it is the player's now).
ensure :: Machine -> Array Synth -> Array Synth
ensure m xs
  | Array.any (\s -> s.name == machineName m) xs = xs
  | otherwise = Array.snoc xs (synthFor m)

-- | A machine's presets for a firmware: its own shelf first, then the rest.
type Shelf = { first :: Array Preset, rest :: Array Preset }

shelf :: Machine -> Firmware -> Array Preset -> Shelf
shelf m f lib =
  let
    mine = Presets.forFirmware f lib
    { yes, no } = Array.partition (onShelf m) mine
  in { first: yes, rest: no }
  where
  isPad p = String.indexOf (Pattern "pad") (String.toLower p.name) == Just 0
  onShelf = case _ of
    -- every Opal sound is a pad; on Obsidian, the pads
    Vetula -> if f == Opal then const true else isPad
    Odonus -> not <<< isPad
    Balistes -> const true
    Melichthys -> const true

-- | The part a source plays on a synth: Odonus head h plays part h + 1 on a
-- | parts synth; anything else plays the whole synth.
partOf :: Synth -> Maybe Int -> Maybe Int
partOf s head
  | isParts s.firmware = Just (Parts.partOfSource head)
  | otherwise = Nothing

-- | Put a sound on a synth, or on one of its parts.
useSound :: String -> Maybe Int -> Sound -> Array Synth -> Array Synth
useSound name part snd xs = case part of
  Nothing -> map (\s -> if s.name == name then onSound snd s else s) xs
  Just n -> Parts.withViews (const n) (map \s -> if s.name == name then onSound snd s else s) xs

onSound :: Sound -> Synth -> Synth
onSound snd s = s { patch = snd.patch, mod = snd.mod, preset = snd.preset, tween = snd.tween }
