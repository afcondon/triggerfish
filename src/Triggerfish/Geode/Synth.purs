-- | **A Geode synth**: a firmware, a patch, and a pool of voices with
-- | Yarns-style allocation, addressed by name. The routing table, the browser
-- | voice and the dashboard name synths, not firmwares, so two synths can run
-- | one firmware with different patches
-- | (docs/kb/plans/geode-in-atlantis.md, step 1).
-- |
-- | The description is the same in both modes; the page realises it in Solo
-- | (`Triggerfish.Geode`), and the Atlantis host will read the same thing.
-- |
-- | A patch is every param by NAME, as geode-web's `firmwares.js` names them,
-- | including the ones the hardware panel never had: in software there is no
-- | limit of jacks (AC, 2026-12-11).
module Triggerfish.Geode.Synth
  ( Synth
  , Patch
  , defaultSynths
  , newSynth
  , defaultPatch
  , instrumentOf
  , assignLabel
  , overflowLabel
  , nextAssign
  , nextOverflow
  , minVoices
  , maxVoices
  , load
  , save
  , onChange
  , find
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (Nullable, notNull, null, toMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Triggerfish.Geode.Modulation (Modulation)
import Triggerfish.Geode.Modulation as Modulation
import Reef.Voices (Assign(..), Instrument, Overflow(..), geodePlaits, geodeRings)
import Triggerfish.Geode.Firmware (Firmware(..), allFirmwares, firmwareFromKey, firmwareKey, firmwareModule, isKit)

-- | Every param the synth sets, by name.
type Patch = Object Number

type Synth =
  { name :: String
  , firmware :: Firmware
  , voices :: Int
  , assign :: Assign
  , overflow :: Overflow
  , patch :: Patch
  -- its LFOs and envelopes, and what they move (Cenote)
  , mod :: Modulation
  -- the preset its sound came from (`Geode.Presets`), if any
  , preset :: Maybe String
  }

minVoices :: Int
minVoices = 1

maxVoices :: Int
maxVoices = 8

-- | One synth per firmware, named for it, so a route saved as `geode:obsidian`
-- | before synths existed still names something.
defaultSynths :: Array Synth
defaultSynths = allFirmwares <#> \f -> newSynth (firmwareKey f) f

-- | A synth as first made: four voices, round-robin, stealing the oldest.
newSynth :: String -> Firmware -> Synth
newSynth name f =
  { name, firmware: f, voices: if isKit f then 1 else 4, assign: RoundRobin, overflow: StealOldest, patch: defaultPatch f, mod: Modulation.none, preset: Just "init" }

-- | A firmware's starting patch: only what differs from the firmware's own
-- | defaults. Obsidian starts on the yellow bank's Tine (bank 3, slot 3).
defaultPatch :: Firmware -> Patch
defaultPatch = case _ of
  Obsidian -> Object.fromFoldable [ Tuple "bank" 3.0, Tuple "slot" 2.0 ]
  _ -> Object.empty

-- | The synth as reef's allocator sees it: a Plaits is a pool of gated voices,
-- | a Rings a pool of struck ones.
instrumentOf :: Synth -> Instrument
instrumentOf s = case firmwareModule s.firmware of
  "Rings" -> geodeRings s.voices s.assign s.overflow
  _ -> geodePlaits s.voices s.assign s.overflow

assignLabel :: Assign -> String
assignLabel = case _ of
  LowestFree -> "lowest free"
  RoundRobin -> "round-robin"
  Random -> "random"

overflowLabel :: Overflow -> String
overflowLabel = case _ of
  Drop -> "drop"
  StealOldest -> "steal oldest"
  StealNearest -> "steal nearest"

nextAssign :: Assign -> Assign
nextAssign = case _ of
  RoundRobin -> Random
  Random -> LowestFree
  LowestFree -> RoundRobin

nextOverflow :: Overflow -> Overflow
nextOverflow = case _ of
  StealOldest -> StealNearest
  StealNearest -> Drop
  Drop -> StealOldest

assignKey :: Assign -> String
assignKey = case _ of
  LowestFree -> "lowest"
  RoundRobin -> "roundrobin"
  Random -> "random"

assignFromKey :: String -> Maybe Assign
assignFromKey k = Array.find (\a -> assignKey a == k) [ LowestFree, RoundRobin, Random ]

overflowKey :: Overflow -> String
overflowKey = case _ of
  Drop -> "drop"
  StealOldest -> "oldest"
  StealNearest -> "nearest"

overflowFromKey :: String -> Maybe Overflow
overflowFromKey k = Array.find (\o -> overflowKey o == k) [ Drop, StealOldest, StealNearest ]

find :: String -> Array Synth -> Maybe Synth
find name = Array.find (\s -> s.name == name)

-- ---------------------------------------------------------------------------
-- The store: this browser's synths, one key, read by every page on the origin
-- ---------------------------------------------------------------------------

type Stored =
  { name :: String
  , firmware :: String
  , voices :: Int
  , assign :: String
  , overflow :: String
  , patch :: Patch
  -- absent before Cenote: read as nothing patched
  , mod :: Nullable Modulation.Stored
  -- absent before presets
  , preset :: Nullable String
  }

-- | The stored synths, or the defaults when none are stored. A stored synth
-- | that does not decode (a firmware this build lacks) is dropped, not the
-- | whole list with it.
load :: Effect (Array Synth)
load = map (maybe' defaultSynths (Array.mapMaybe decode) <<< toMaybe) loadImpl
  where
  maybe' d f = case _ of
    Nothing -> d
    Just xs -> f xs
  decode (s :: Stored) = do
    firmware <- firmwareFromKey s.firmware
    pure
      { name: s.name
      , firmware
      , voices: clamp minVoices maxVoices s.voices
      , assign: fromMaybe RoundRobin (assignFromKey s.assign)
      , overflow: fromMaybe StealOldest (overflowFromKey s.overflow)
      , patch: s.patch
      , mod: maybe Modulation.none Modulation.decode (toMaybe s.mod)
      , preset: toMaybe s.preset
      }

save :: Array Synth -> Effect Unit
save = saveImpl <<< map \s ->
  ({ name: s.name, firmware: firmwareKey s.firmware, voices: s.voices
   , assign: assignKey s.assign, overflow: overflowKey s.overflow, patch: s.patch
   -- untouched modulation stores as nothing, so a synth Cenote has not
   -- modulated stores as it did before
   , mod: if s.mod == Modulation.none then null else notNull (Modulation.encode s.mod)
   , preset: maybe null notNull s.preset } :: Stored)

foreign import loadImpl :: Effect (Nullable (Array Stored))
foreign import saveImpl :: Array Stored -> Effect Unit

-- | Run when another tab on the origin changes the synths.
foreign import onChange :: Effect Unit -> Effect Unit

