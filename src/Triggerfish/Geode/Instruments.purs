-- | **Each machine's own synth**: what Odonus, Vetula and Balistes sound
-- | like out of the box, with nothing routed by hand (AC, 2026-12-14).
-- |
-- | - Odonus (and Melichthys's heads): one `mixed-parts` synth, a part per
-- |   head, so the four heads are four voices, a string quartet; each head
-- |   chooses its engine (Obsidian, Beryl or Opal, and Calcite for the
-- |   curious); its four outputs are the mixer's odonus 1-4.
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
  , useEngineSound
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
  Odonus -> Synth.newSynth (machineName m) MixedParts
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

-- | The stored synths, or the machines' own when none are stored. Odonus's,
-- | when it was made on `obsidian-parts`, is moved to `mixed-parts`, whose
-- | parts on Obsidian sound as `obsidian-parts`' do to the bit (geode-web
-- | `test/mixed.mjs`), so that its heads can choose their engines.
load :: Effect (Array Synth)
load = map (map upgrade) (Synth.loadOr defaults)
  where
  upgrade s
    | s.name == machineName Odonus && s.firmware == ObsidianParts = s { firmware = MixedParts }
    | otherwise = s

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
    -- on Obsidian, all but the pads; on its other engines, everything
    Odonus -> if f == Obsidian then not <<< isPad else const true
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

-- | Put a sound of engine `e`'s on part `n` of a `mixed-parts` synth,
-- | moving the part to that engine.
useEngineSound :: String -> Int -> Firmware -> Sound -> Array Synth -> Array Synth
useEngineSound name n e snd = Parts.withViews (const n) (map \s -> if s.name == name then (onSound snd s) { firmware = e } else s)

onSound :: Sound -> Synth -> Synth
onSound snd s = s { patch = snd.patch, mod = snd.mod, preset = snd.preset, tween = snd.tween }
