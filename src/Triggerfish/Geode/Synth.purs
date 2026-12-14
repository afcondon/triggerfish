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
  , Part
  , newPart
  , partCount
  , newSynth
  , defaultPatch
  , instrumentOf
  , assignLabel
  , overflowLabel
  , nextAssign
  , nextOverflow
  , minVoices
  , maxVoices
  , loadOr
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
import Triggerfish.Geode.Tween (TweenTo)
import Reef.Voices (Assign(..), Instrument, Overflow(..), geodePlaits, geodeRings)
import Triggerfish.Geode.Firmware (Firmware(..), firmwareFromKey, firmwareKey, firmwareModule, isParts, ownsVoices)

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
  -- the sound it tweens to, by its `tween` knob (`Geode.Tween`)
  , tween :: Maybe TweenTo
  -- a parts synth's eight sounds (`Geode.Parts`); empty for any other
  , parts :: Array Part
  }

-- | One part of a parts synth: a sound on its engine, as a synth of that
-- | firmware would hold it, so that firmware's presets are the part's. Its
-- | params are named as the engine's (`timbre`); the module's are
-- | `part3.timbre` on `obsidian-parts`, whose parts are all Obsidian, and
-- | `part3.obsidian_timbre` on `mixed-parts`, whose parts each choose. Where it
-- | sits in the mix (level, pan, output) and how many voices it takes are the
-- | synth's own patch, not the sound's.
type Part = { engine :: Firmware, patch :: Patch, mod :: Modulation, preset :: Maybe String, tween :: Maybe TweenTo }

-- | geode-web's `obsidian-parts` has eight.
partCount :: Int
partCount = 8

-- | A part as first made: the firmware's own sound for it (geode-web starts
-- | parts 1 to 4 on the yellow bank and 5 to 8 on the red), from no preset.
newPart :: Part
newPart = { engine: Obsidian, patch: Object.empty, mod: Modulation.none, preset: Nothing, tween: Nothing }

minVoices :: Int
minVoices = 1

maxVoices :: Int
maxVoices = 8

-- | A synth as first made: four voices, round-robin, stealing the oldest.
newSynth :: String -> Firmware -> Synth
newSynth name f =
  { name, firmware: f, voices: if ownsVoices f then 1 else 4, assign: RoundRobin, overflow: StealOldest, patch: defaultPatch f, mod: Modulation.none
  , preset: if isParts f then Nothing else Just "init"
  , tween: Nothing
  , parts: if isParts f then Array.replicate partCount newPart else [] }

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
  -- absent unless it tweens
  , tween :: Nullable TweenTo
  -- absent but on a parts synth
  , parts :: Array StoredPart
  }

-- | `engine` is absent from parts stored before `mixed-parts` (2026-12-14),
-- | and reads as Obsidian.
type StoredPart = { engine :: Nullable String, patch :: Patch, mod :: Nullable Modulation.Stored, preset :: Nullable String, tween :: Nullable TweenTo }

-- | The stored synths, or `defaults` when none are stored (the machines'
-- | own, `Instruments.load`). A stored synth that does not decode (a
-- | firmware this build lacks) is dropped, not the whole list with it.
loadOr :: Array Synth -> Effect (Array Synth)
loadOr defaults = map (maybe' defaults (Array.mapMaybe decode) <<< toMaybe) loadImpl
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
      , tween: toMaybe s.tween
      -- a parts synth always has its eight: a short list is filled out
      , parts:
          if isParts firmware then
            let ps = map decodePart s.parts
            in ps <> Array.replicate (partCount - Array.length ps) newPart
          else []
      }
  decodePart (p :: StoredPart) =
    { engine: fromMaybe Obsidian (toMaybe p.engine >>= firmwareFromKey)
    , patch: p.patch, mod: maybe Modulation.none Modulation.decode (toMaybe p.mod), preset: toMaybe p.preset, tween: toMaybe p.tween }

save :: Array Synth -> Effect Unit
save = saveImpl <<< map \s ->
  ({ name: s.name, firmware: firmwareKey s.firmware, voices: s.voices
   , assign: assignKey s.assign, overflow: overflowKey s.overflow, patch: s.patch
   -- untouched modulation stores as nothing, so a synth Cenote has not
   -- modulated stores as it did before
   , mod: if s.mod == Modulation.none then null else notNull (Modulation.encode s.mod)
   , preset: maybe null notNull s.preset
   , tween: maybe null notNull s.tween
   , parts: s.parts <#> \p ->
       { engine: notNull (firmwareKey p.engine)
       , patch: p.patch
       , mod: if p.mod == Modulation.none then null else notNull (Modulation.encode p.mod)
       , preset: maybe null notNull p.preset
       , tween: maybe null notNull p.tween } } :: Stored)

foreign import loadImpl :: Effect (Nullable (Array Stored))
foreign import saveImpl :: Array Stored -> Effect Unit

-- | Run when another tab on the origin changes the synths.
foreign import onChange :: Effect Unit -> Effect Unit

