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
  ) where

import Prelude

import Data.Array (find)
import Data.Maybe (Maybe)

-- | A closed type, so a firmware geode-web does not ship is a build error
-- | rather than a silent voice.
data Firmware = Obsidian | Mica | Galena | Calcite

derive instance Eq Firmware
derive instance Ord Firmware

allFirmwares :: Array Firmware
allFirmwares = [ Obsidian, Mica, Galena, Calcite ]

-- | Its name in geode-web, which is also its stored spelling: a wire format.
firmwareKey :: Firmware -> String
firmwareKey = case _ of
  Obsidian -> "obsidian"
  Mica -> "mica"
  Galena -> "galena"
  Calcite -> "calcite"

firmwareFromKey :: String -> Maybe Firmware
firmwareFromKey k = find (\f -> firmwareKey f == k) allFirmwares

firmwareLabel :: Firmware -> String
firmwareLabel = case _ of
  Obsidian -> "Obsidian"
  Mica -> "Mica"
  Galena -> "Galena"
  Calcite -> "Calcite"

-- | The module the firmware runs on.
firmwareModule :: Firmware -> String
firmwareModule = case _ of
  Obsidian -> "Plaits"
  Mica -> "Plaits"
  Galena -> "Rings"
  Calcite -> "Rings"

firmwareSummary :: Firmware -> String
firmwareSummary = case _ of
  Obsidian -> "Obsidian (Plaits): 4-operator FM, the yellow bank's Tine"
  Mica -> "Mica (Plaits): a McMullen chord on every note"
  Galena -> "Galena (Rings): wide chords, overlapping tails"
  Calcite -> "Calcite (Rings): resonators in just intonation"
