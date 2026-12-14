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
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple)
import Data.Tuple.Nested ((/\))
import Foreign.Object as Object
import Reef.Selene.Model (LfoWave(..))
import Triggerfish.Geode.Modulation (Modulation, Source(..))
import Triggerfish.Selene.EnvLibrary as Library
import Data.Nullable (Nullable, notNull, null, toMaybe)
import Triggerfish.Geode.Tween (TweenTo)
import Effect (Effect)
import Triggerfish.Geode.Firmware (Firmware(..), allFirmwares, firmwareFromKey, firmwareKey, isParts)
import Triggerfish.Geode.Modulation as Modulation
import Triggerfish.Geode.Synth (Patch, Synth, defaultPatch)

-- | A preset can name another to tween to (`Geode.Tween`): kept with it, so
-- | a tweening sound saved is a tweening sound chosen.
type Preset = { name :: String, firmware :: Firmware, patch :: Patch, mod :: Modulation, tween :: Maybe TweenTo }

-- | What choosing a preset puts into a synth.
type Sound = { patch :: Patch, mod :: Modulation, preset :: Maybe String, tween :: Maybe TweenTo }

soundOf :: Synth -> Sound
soundOf s = { patch: s.patch, mod: s.mod, preset: s.preset, tween: s.tween }

presetSound :: Preset -> Sound
presetSound p = { patch: p.patch, mod: p.mod, preset: Just p.name, tween: p.tween }

-- | Whether a synth's sound has moved from its preset's. A synth whose
-- | preset is gone (deleted, or never had one) has nothing to compare to.
edited :: Array Preset -> Synth -> Boolean
edited lib s = case s.preset >>= \n -> lookup s.firmware n lib of
  Just p -> p.patch /= s.patch || p.mod /= s.mod || p.tween /= s.tween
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

-- | The presets shipped with Triggerfish: per firmware a clean `init`
-- | (its starting sound, nothing patched), and for each synth a few
-- | starters, each one idea of modulation on top of init.
-- |
-- | **Written, not heard** (2026-12-13): chosen from the params' names and
-- | what the modules' manuals say they do, to be starting points to turn
-- | from. They are meant to be replaced by AC's own sounds as they come.
-- | The envelopes are Selene's starting shapes by name
-- | (`Selene.EnvLibrary`), so they read the same on both pages.
defaults :: Array Preset
defaults = Array.filter (not <<< isParts) allFirmwares >>= \f -> [ preset f "init" [] Modulation.none ] <> starters f

-- | A firmware's starting patch with a few params set over it.
preset :: Firmware -> String -> Array (Tuple String Number) -> Modulation -> Preset
preset f name extra m = { name, firmware: f, patch: Object.union (Object.fromFoldable extra) (defaultPatch f), mod: m, tween: Nothing }

starters :: Firmware -> Array Preset
starters = case _ of
  Obsidian ->
    [ preset Obsidian "pluck" [ "timbre" /\ 0.3, "decay" /\ 0.4 ]
        (env 0 "pluck" # jack "timbre" (FromEnvelope 0) 0.6)
    , preset Obsidian "swell" [ "timbre" /\ 0.2, "decay" /\ 0.8 ]
        (env 0 "swell" # jack "timbre" (FromEnvelope 0) 0.7)
    , preset Obsidian "slow drift" [ "morph" /\ 0.5 ]
        (lfo 0 WaveSin true 0.25 0.25 # jack "morph" (FromLfo 0) 0.4)
    , preset Obsidian "wobble" [ "harmonics" /\ 0.5 ]
        (lfo 1 WaveTri false 0.5 0.5 # jack "harmonics" (FromLfo 1) (-0.3))
    -- Pads, for Vetula's held chords (2026-12-14). The green bank, because
    -- it is the bank a held note sustains today: the gate holds its LPG
    -- open and DECAY is the release. Each opens its modulation index slowly
    -- under one of Selene's slow envelopes, beats a little from DETUNE, and
    -- moves under a free LFO spread across the voices so a chord's notes
    -- drift apart. Checked offline (sustain, release, beating), not by ear.
    , pad "pad: warm" 5 5 0.25 0.15 "pad" 0.5 (lfo 0 WaveSin false 0.15 0.25 # jack "morph" (FromLfo 0) 0.25)
    , pad "pad: strings" 1 1 0.2 0.1 "swell" 0.45 (lfo 0 WaveTri false 0.2 0.33 # jack "detune" (FromLfo 0) 0.2)
    , pad "pad: hollow" 3 2 0.2 0.1 "tide" 0.4 (lfo 0 WaveSin false 0.08 0.125 # jack "morph" (FromLfo 0) 0.3)
    , pad "pad: glass" 6 11 0.15 0.05 "bloom" 0.3 (lfo 0 WaveSin false 0.1 0.25 # jack "morph" (FromLfo 0) 0.2)
    ]
  Mica ->
    [ preset Mica "strum" [ "decay" /\ 0.35 ]
        (env 0 "pluck" # jack "timbre" (FromEnvelope 0) 0.5)
    , preset Mica "slow drift" [ "morph" /\ 0.4 ]
        (lfo 0 WaveSin true 0.125 0.25 # jack "morph" (FromLfo 0) 0.4)
    , preset Mica "shifting voicings" []
        (lfo 1 WaveRnd true 0.5 0.0 # jack "timbre" (FromLfo 1) 0.5)
    ]
  Galena ->
    [ preset Galena "struck" [ "brightness" /\ 0.4, "damping" /\ 0.5 ]
        (env 0 "pluck" # jack "brightness" (FromEnvelope 0) 0.5)
    , preset Galena "slow drift" [ "position" /\ 0.3 ]
        (lfo 0 WaveSin true 0.25 0.25 # jack "position" (FromLfo 0) 0.4)
    ]
  Calcite ->
    [ preset Calcite "bloom" [ "brightness" /\ 0.3, "damping" /\ 0.7 ]
        (env 0 "bloom" # jack "brightness" (FromEnvelope 0) 0.6)
    , preset Calcite "slow drift" [ "position" /\ 0.3 ]
        (lfo 0 WaveSin true 0.125 0.25 # jack "position" (FromLfo 0) 0.4)
    ]
  ObsidianKit -> []
  -- Opal's own envelope makes the pad; these are registrations and effects
  -- over it, written from geode-web's INTERFACE.md, not yet heard
  Opal ->
    [ preset Opal "strings" [ "registration" /\ 0.5, "attack" /\ 0.55, "sustain" /\ 0.8, "release" /\ 0.65, "fx" /\ 1.0, "fx_amount" /\ 0.5, "width" /\ 0.7 ] Modulation.none
    , preset Opal "low strings" [ "registration" /\ 0.15, "attack" /\ 0.6, "sustain" /\ 0.85, "release" /\ 0.7, "tone" /\ 0.6, "fx" /\ 1.0, "fx_amount" /\ 0.4, "width" /\ 0.5 ] Modulation.none
    , preset Opal "choir" [ "registration" /\ 0.45, "attack" /\ 0.65, "sustain" /\ 0.8, "release" /\ 0.7, "fx" /\ 3.0, "fx_amount" /\ 0.5, "width" /\ 0.6 ] Modulation.none
    , preset Opal "glass organ" [ "registration" /\ 0.85, "attack" /\ 0.3, "sustain" /\ 0.9, "release" /\ 0.5, "fx" /\ 2.0, "fx_amount" /\ 0.4, "width" /\ 0.8 ] Modulation.none
    , preset Opal "slow swell" [ "registration" /\ 0.5, "attack" /\ 0.8, "sustain" /\ 1.0, "release" /\ 0.8, "detune" /\ 0.4, "fx" /\ 1.0, "fx_amount" /\ 0.7, "width" /\ 0.9 ] (lfo 0 WaveSin false 0.1 0.0 # jack "fx_amount" (FromLfo 0) 0.3)
    ]
  -- Rings as it ships: one starting point per resonator (`model`: 0
  -- modal, 1 sympathetic strings, 2 string, 3 FM voice, 5 string and
  -- reverb), one voice so a head's line does not ping-pong between Rings'
  -- outputs. Written from geode-web's INTERFACE.md, not yet heard.
  Beryl ->
    [ preset Beryl "marimba" [ "model" /\ 0.0, "structure" /\ 0.25, "brightness" /\ 0.55, "damping" /\ 0.35, "position" /\ 0.2 ] Modulation.none
    , preset Beryl "bell" [ "model" /\ 0.0, "structure" /\ 0.6, "brightness" /\ 0.65, "damping" /\ 0.65, "position" /\ 0.3 ] Modulation.none
    , preset Beryl "string" [ "model" /\ 2.0, "structure" /\ 0.3, "brightness" /\ 0.5, "damping" /\ 0.55, "position" /\ 0.25 ] Modulation.none
    , preset Beryl "sympathetic" [ "model" /\ 1.0, "structure" /\ 0.5, "brightness" /\ 0.45, "damping" /\ 0.7, "position" /\ 0.4 ] Modulation.none
    , preset Beryl "fm voice" [ "model" /\ 3.0, "structure" /\ 0.4, "brightness" /\ 0.5, "damping" /\ 0.5, "position" /\ 0.5 ] Modulation.none
    , preset Beryl "string and reverb" [ "model" /\ 5.0, "structure" /\ 0.4, "brightness" /\ 0.5, "damping" /\ 0.75, "position" /\ 0.3 ]
        (lfo 0 WaveSin true 0.125 0.25 # jack "position" (FromLfo 0) 0.3)
    ]
  -- a parts synth's parts take their engine's presets
  ObsidianParts -> []
  MixedParts -> []
  where
  env i shape = Modulation.none { envelopes = fromMaybe Modulation.none.envelopes (Array.updateAt i (starter shape) Modulation.none.envelopes) }
  starter shape = maybe Modulation.defaultEnvelope (_.slot) (Array.find (\st -> st.name == shape) Library.starters)
  lfo i w tempo rate spread =
    let l = { slot: (Modulation.onlyWave w Modulation.defaultLfo.slot) { rate = rate }, tempo, spread }
    in Modulation.none { lfos = fromMaybe Modulation.none.lfos (Array.updateAt i l Modulation.none.lfos) }
  jack name src amount m = m { jacks = Object.insert name { source: src, amount } m.jacks }
  -- A green-bank pad: its algorithm (slot), ratio set (HARMONICS steps
  -- through sixteen), detune and resting index, an envelope opening the
  -- index, and the LFO on top. DECAY 0.92 is a release of about two seconds.
  pad name slot ratioSet detune timbre shape depth m =
    preset Obsidian name
      [ "bank" /\ 0.0, "slot" /\ toNumber slot, "harmonics" /\ ((toNumber ratioSet + 0.5) / 16.0)
      , "timbre" /\ timbre, "decay" /\ 0.92, "detune" /\ detune ]
      (envInto 0 shape (m # jack "timbre" (FromEnvelope 0) depth))
  envInto i shape m = m { envelopes = fromMaybe m.envelopes (Array.updateAt i (starter shape) m.envelopes) }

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

-- | `tween` is absent on a preset stored before tweening, and on one that
-- | does not tween.
type Stored = { name :: String, firmware :: String, patch :: Patch, mod :: Modulation.Stored, tween :: Nullable TweenTo }

-- | The stored presets, or the defaults when none are stored. One that does
-- | not decode (a firmware this build lacks) is dropped, not the rest.
-- | The stored library, or the defaults when none is stored. A firmware
-- | the stored library has no preset of (one added to Geode since it was
-- | saved: Beryl, 2026-12-14) takes its defaults, so a browser that has saved
-- | presets is offered the new firmware's as a fresh one is.
load :: Effect (Array Preset)
load = loadImpl <#> \stored -> case toMaybe stored of
  Nothing -> defaults
  Just xs ->
    let mine = Array.mapMaybe decode xs
    in mine <> Array.filter (\d -> not (Array.any (\p -> p.firmware == d.firmware) mine)) defaults
  where
  decode (s :: Stored) = firmwareFromKey s.firmware <#> \firmware ->
    { name: s.name, firmware, patch: s.patch, mod: Modulation.decode s.mod, tween: toMaybe s.tween }

save :: Array Preset -> Effect Unit
save = saveImpl <<< map \p ->
  ({ name: p.name, firmware: firmwareKey p.firmware, patch: p.patch, mod: Modulation.encode p.mod, tween: maybe null notNull p.tween } :: Stored)

foreign import loadImpl :: Effect (Nullable (Array Stored))
foreign import saveImpl :: Array Stored -> Effect Unit

-- | Run when another tab on the origin changes the presets.
foreign import onChange :: Effect Unit -> Effect Unit
