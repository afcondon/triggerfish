-- | The Geode firmwares Triggerfish can play, as data: their names, labels and
-- | stored spellings. Pure, so the routing table can name a firmware without
-- | reaching for the audio engine (`Triggerfish.Geode`).
module Triggerfish.Geode.Firmware
  ( Firmware(..)
  , allFirmwares
  , firmwareKey
  , firmwareFromKey
  , firmwareLabel
  , firmwareModule
  , firmwareSummary
  , isKit
  , isParts
  , ownsVoices
  , partEngines
  , enginePrefix
  , engineValue
  ) where

import Prelude

import Data.Array (find)
import Data.Maybe (Maybe)

-- | A closed type, so a firmware geode-web does not ship is a build error
-- | rather than a silent voice.
data Firmware = Obsidian | Mica | Galena | Calcite | ObsidianKit | ObsidianParts | Opal | Beryl | MixedParts

derive instance Eq Firmware
derive instance Ord Firmware

allFirmwares :: Array Firmware
allFirmwares = [ Obsidian, Mica, Galena, Calcite, ObsidianKit, ObsidianParts, Opal, Beryl, MixedParts ]

-- | Its name in geode-web, which is also its stored spelling: a wire format.
firmwareKey :: Firmware -> String
firmwareKey = case _ of
  Obsidian -> "obsidian"
  Mica -> "mica"
  Galena -> "galena"
  Calcite -> "calcite"
  ObsidianKit -> "obsidian-kit"
  ObsidianParts -> "obsidian-parts"
  Opal -> "opal"
  Beryl -> "beryl"
  MixedParts -> "mixed-parts"

firmwareFromKey :: String -> Maybe Firmware
firmwareFromKey k = find (\f -> firmwareKey f == k) allFirmwares

firmwareLabel :: Firmware -> String
firmwareLabel = case _ of
  Obsidian -> "Obsidian"
  Mica -> "Mica"
  Galena -> "Galena"
  Calcite -> "Calcite"
  ObsidianKit -> "Obsidian kit"
  ObsidianParts -> "Obsidian parts"
  Opal -> "Opal"
  Beryl -> "Beryl"
  MixedParts -> "Parts"

-- | The module the firmware runs on.
firmwareModule :: Firmware -> String
firmwareModule = case _ of
  Obsidian -> "Plaits"
  Mica -> "Plaits"
  Galena -> "Rings"
  Calcite -> "Rings"
  ObsidianKit -> "Plaits"
  ObsidianParts -> "Plaits"
  Opal -> "Rings"
  Beryl -> "Rings"
  MixedParts -> "Plaits & Rings"

firmwareSummary :: Firmware -> String
firmwareSummary = case _ of
  Obsidian -> "Obsidian (Plaits): 4-operator FM, in four banks of eight"
  Mica -> "Mica (Plaits): a McMullen chord on every note"
  Galena -> "Galena (Rings): wide chords, overlapping tails"
  Calcite -> "Calcite (Rings): resonators in just intonation"
  ObsidianKit -> "Obsidian kit (Plaits ×16): a drum kit, sixteen pads struck by note, each its own Obsidian voice"
  ObsidianParts -> "Obsidian parts (Plaits ×8): eight Obsidian sounds in one synth, each played at any pitch; Odonus head n plays part n"
  Opal -> "Opal (Rings' string synth): a string machine for pads, every note its own voice and envelope; 24 voices"
  Beryl -> "Beryl (Rings, as it ships): six resonators, modal to strings and reverb, struck by notes"
  MixedParts -> "Parts (Plaits & Rings ×8): eight sounds in one synth, each on Obsidian, Beryl, Opal or Calcite; Odonus head n plays part n"

-- | A kit (geode-web's `obsidian-kit`, 2026-12-12): one module of sixteen
-- | pads, each its own patch, struck by note (General MIDI's drum keys, as
-- | Balistes' lanes send them). It takes no voices from reef: a note strikes
-- | whichever pads have that key, and a pad's choke group, not a note-off,
-- | ends another.
isKit :: Firmware -> Boolean
isKit = case _ of
  ObsidianKit -> true
  _ -> false

-- | Parts (geode-web's `obsidian-parts`, 2026-12-13): one module of eight
-- | parts, each its own Obsidian sound, played at any pitch and addressed by
-- | part. It takes no voices from reef either: a part allocates its own
-- | (1 to 4), and which part a note goes to is the source's (Odonus head n,
-- | part n).
isParts :: Firmware -> Boolean
isParts = case _ of
  ObsidianParts -> true
  MixedParts -> true
  _ -> false

-- | Whether the firmware gives notes to its voices itself, so reef chooses
-- | none and the synth is one module: the kit, the parts, and Opal
-- | (geode-web's `opal`, 2026-12-14: 24 voices, each note its own, with its
-- | own ADSR).
ownsVoices :: Firmware -> Boolean
ownsVoices = case _ of
  ObsidianKit -> true
  ObsidianParts -> true
  MixedParts -> true
  Opal -> true
  _ -> false

-- | The engines a part of `mixed-parts` can be, in the module's order.
partEngines :: Array Firmware
partEngines = [ Obsidian, Beryl, Opal, Calcite ]

-- | How `mixed-parts` names an engine's params: `part3.opal_release`.
enginePrefix :: Firmware -> String
enginePrefix = firmwareKey

-- | An engine's value for a part's `engine` param; Obsidian for anything a
-- | part cannot be.
engineValue :: Firmware -> Number
engineValue = case _ of
  Beryl -> 1.0
  Opal -> 2.0
  Calcite -> 3.0
  _ -> 0.0
