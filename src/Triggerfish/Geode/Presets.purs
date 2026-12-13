-- | **Presets**: a synth's sound, kept by name, to come back to.
-- |
-- | A preset is a firmware's patch and modulation: every param, the LFOs,
-- | the envelopes and every jack. Not the pool (voices, assignment,
-- | overflow): those say how the synth is played, so changing sound
-- | mid-piece leaves them be (AC, 2026-12-13). A preset belongs to its
-- | firmware; an Obsidian preset is offered only to Obsidians.
-- |
-- | Choosing one replaces the sound wholesale: a param it does not set
-- | goes back to the firmware's own, a jack it lacks is pulled.
-- |
-- | A synth names the preset it came from (`Synth.preset`), and whether it
-- | has been edited since is not stored but seen, by comparing the two.
-- |
-- | This browser's presets, one key, read by every page on the origin. With
-- | none stored, the library is the defaults.
module Triggerfish.Geode.Presets
  ( Preset
  , Sound
  , soundOf
  , presetSound
  , edited
  , forFirmware
  , lookup
  , put
  , remove
  , defaults
  , restoreDefaults
  , wipe
  , ownCount
  , load
  , save
  , onChange
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Triggerfish.Geode.Firmware (Firmware, allFirmwares, firmwareFromKey, firmwareKey)
import Triggerfish.Geode.Modulation (Modulation)
import Triggerfish.Geode.Modulation as Modulation
import Triggerfish.Geode.Synth (Patch, Synth, defaultPatch)

type Preset = { name :: String, firmware :: Firmware, patch :: Patch, mod :: Modulation }

-- | What choosing a preset puts into a synth.
type Sound = { patch :: Patch, mod :: Modulation, preset :: Maybe String }

soundOf :: Synth -> Sound
soundOf s = { patch: s.patch, mod: s.mod, preset: s.preset }

presetSound :: Preset -> Sound
presetSound p = { patch: p.patch, mod: p.mod, preset: Just p.name }

-- | Whether a synth's sound has moved from its preset's. A synth whose
-- | preset is gone (deleted, or never had one) has nothing to compare to.
edited :: Array Preset -> Synth -> Boolean
edited lib s = case s.preset >>= \n -> lookup s.firmware n lib of
  Just p -> p.patch /= s.patch || p.mod /= s.mod
  Nothing -> false

forFirmware :: Firmware -> Array Preset -> Array Preset
forFirmware f = Array.filter (\p -> p.firmware == f)

lookup :: Firmware -> String -> Array Preset -> Maybe Preset
lookup f n = Array.find (\p -> p.firmware == f && p.name == n)

-- | Keep a preset: over the one of its name on its firmware, or added.
put :: Preset -> Array Preset -> Array Preset
put p lib = case Array.findIndex (same p) lib of
  Just i -> maybe lib identity (Array.updateAt i p lib)
  Nothing -> Array.snoc lib p

remove :: Firmware -> String -> Array Preset -> Array Preset
remove f n = Array.filter (\p -> not (p.firmware == f && p.name == n))

same :: Preset -> Preset -> Boolean
same a b = a.firmware == b.firmware && a.name == b.name

-- | The presets shipped with Triggerfish: for now an `init` per firmware,
-- | the firmware's starting sound with nothing patched.
defaults :: Array Preset
defaults = allFirmwares <#> \f -> { name: "init", firmware: f, patch: defaultPatch f, mod: Modulation.none }

-- | A firmware's shipped presets back as they shipped, over any edits to
-- | them. Presets of your own are kept.
restoreDefaults :: Firmware -> Array Preset -> Array Preset
restoreDefaults f lib = Array.foldl (flip put) lib (forFirmware f defaults)

-- | The nuclear option: a firmware's presets are only its shipped ones.
wipe :: Firmware -> Array Preset -> Array Preset
wipe f lib = Array.filter (\p -> p.firmware /= f) lib <> forFirmware f defaults

-- | How many of a firmware's presets are your own, which `wipe` deletes.
ownCount :: Firmware -> Array Preset -> Int
ownCount f lib = Array.length (Array.filter (\p -> not (isDefaultName p)) (forFirmware f lib))
  where
  isDefaultName p = Array.any (\d -> d.name == p.name) (forFirmware f defaults)

-- ---------------------------------------------------------------------------
-- The store
-- ---------------------------------------------------------------------------

type Stored = { name :: String, firmware :: String, patch :: Patch, mod :: Modulation.Stored }

-- | The stored presets, or the defaults when none are stored. One that does
-- | not decode (a firmware this build lacks) is dropped, not the rest.
load :: Effect (Array Preset)
load = loadImpl <#> \stored -> case toMaybe stored of
  Nothing -> defaults
  Just xs -> Array.mapMaybe decode xs
  where
  decode (s :: Stored) = firmwareFromKey s.firmware <#> \firmware ->
    { name: s.name, firmware, patch: s.patch, mod: Modulation.decode s.mod }

save :: Array Preset -> Effect Unit
save = saveImpl <<< map \p ->
  ({ name: p.name, firmware: firmwareKey p.firmware, patch: p.patch, mod: Modulation.encode p.mod } :: Stored)

foreign import loadImpl :: Effect (Nullable (Array Stored))
foreign import saveImpl :: Array Stored -> Effect Unit

-- | Run when another tab on the origin changes the presets.
foreign import onChange :: Effect Unit -> Effect Unit
