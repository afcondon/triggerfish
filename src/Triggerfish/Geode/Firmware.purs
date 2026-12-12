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
  ) where

import Prelude

import Data.Array (find)
import Data.Maybe (Maybe)

-- | A closed type, so a firmware geode-web does not ship is a build error
-- | rather than a silent voice.
data Firmware = Obsidian | Mica | Galena | Calcite | ObsidianKit

derive instance Eq Firmware
derive instance Ord Firmware

allFirmwares :: Array Firmware
allFirmwares = [ Obsidian, Mica, Galena, Calcite, ObsidianKit ]

-- | Its name in geode-web, which is also its stored spelling: a wire format.
firmwareKey :: Firmware -> String
firmwareKey = case _ of
  Obsidian -> "obsidian"
  Mica -> "mica"
  Galena -> "galena"
  Calcite -> "calcite"
  ObsidianKit -> "obsidian-kit"

firmwareFromKey :: String -> Maybe Firmware
firmwareFromKey k = find (\f -> firmwareKey f == k) allFirmwares

firmwareLabel :: Firmware -> String
firmwareLabel = case _ of
  Obsidian -> "Obsidian"
  Mica -> "Mica"
  Galena -> "Galena"
  Calcite -> "Calcite"
  ObsidianKit -> "Obsidian kit"

-- | The module the firmware runs on.
firmwareModule :: Firmware -> String
firmwareModule = case _ of
  Obsidian -> "Plaits"
  Mica -> "Plaits"
  Galena -> "Rings"
  Calcite -> "Rings"
  ObsidianKit -> "Plaits"

firmwareSummary :: Firmware -> String
firmwareSummary = case _ of
  Obsidian -> "Obsidian (Plaits): 4-operator FM, in four banks of eight"
  Mica -> "Mica (Plaits): a McMullen chord on every note"
  Galena -> "Galena (Rings): wide chords, overlapping tails"
  Calcite -> "Calcite (Rings): resonators in just intonation"
  ObsidianKit -> "Obsidian kit (Plaits ×16): a drum kit, sixteen pads struck by note, each its own Obsidian voice"

-- | A kit (geode-web's `obsidian-kit`, 2026-12-12): one module of sixteen
-- | pads, each its own patch, struck by note (General MIDI's drum keys, as
-- | Balistes' lanes send them). It takes no voices from reef: a note strikes
-- | whichever pads have that key, and a pad's choke group, not a note-off,
-- | ends another.
isKit :: Firmware -> Boolean
isKit = case _ of
  ObsidianKit -> true
  _ -> false
