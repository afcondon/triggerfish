-- | **A parts synth seen one part at a time** (geode-web's `obsidian-parts`
-- | and `mixed-parts`).
-- |
-- | Each part is a sound on its engine (`Synth.Part`): always Obsidian on
-- | `obsidian-parts`, and Obsidian, Beryl, Opal or Calcite on `mixed-parts`.
-- | Cenote shows the chosen part as if it were a synth of its engine: the same sheet, modulation, presets
-- | and Twister page, on a VIEW of the synth, and every edit made to the view
-- | is written back into that part. Nothing that edits a synth needs to know
-- | parts exist.
-- |
-- | Where a part sits (its level, pan and output) and how many voices it
-- | takes are the synth's own patch, as the module names them (`part3.pan`):
-- | a preset is a sound and does not move it.
module Triggerfish.Geode.Parts
  ( soundParams
  , soundParamsOf
  , moduleName
  , engineOf
  , withEngine
  , partVoice
  , placeParams
  , paramName
  , view
  , unview
  , withViews
  , modulePatch
  , moduleJacks
  , partPanels
  , partOfSource
  , outputs
  , defaultOut
  , outOf
  , buses
  , busOf
  ) where

import Prelude

import Data.Array as Array
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Triggerfish.Geode.Firmware (Firmware(..), enginePrefix, engineValue, firmwareKey, isParts, partEngines)
import Triggerfish.Geode.Panels (Panels, paramsOf)
import Triggerfish.Geode.Synth (Part, Patch, Synth, newPart, partCount)
import Triggerfish.Geode.Tween as Tween

-- | The params of Obsidian's that a part takes: its sound, and how far it
-- | tweens to another (`Geode.Tween`).
soundParams :: Array String
soundParams = [ "bank", "slot", "harmonics", "timbre", "morph", "decay", "fold", "detune", "tween" ]

-- | The params of an engine's that a part takes, by the engine's own names.
-- | What a part does not take is the host's (a Rings' V/OCT and its tonic)
-- | or the module's (`level`, `pan`, `out`, Obsidian's `voices`).
soundParamsOf :: Firmware -> Array String
soundParamsOf = case _ of
  Obsidian -> soundParams
  Beryl -> [ "structure", "brightness", "damping", "position", "model", "polyphony" ]
  Opal -> [ "registration", "attack", "decay", "sustain", "release", "velocity", "detune", "width", "tone", "fx", "fx_amount" ]
  Calcite -> [ "tuning", "chord", "brightness", "damping", "position", "tonic", "temper", "model", "pitch_mode", "tintinnabuli" ]
  _ -> []

-- | Part `n`'s param `p`, on engine `e`, as the module of firmware `f` names
-- | it: `part3.timbre` on `obsidian-parts`; on `mixed-parts` a place keeps
-- | its name (`part3.pan`), and a sound's takes its engine's
-- | (`part3.opal_release`, `part3.obsidian_voices`).
moduleName :: Firmware -> Firmware -> Int -> String -> String
moduleName f e n p
  | f /= MixedParts = paramName n p
  | p `Array.elem` [ "level", "pan", "out", "engine" ] = paramName n p
  | p == "voices" = paramName n "obsidian_voices"
  | otherwise = paramName n (enginePrefix e <> "_" <> p)

-- | The engine part `n` plays: Obsidian for any part of `obsidian-parts`.
engineOf :: Synth -> Int -> Firmware
engineOf s n = maybe Obsidian _.engine (Array.index s.parts (n - 1))

-- | Part `n` on engine `e` with `sound`, its preset's: a part keeps its
-- | place; only `mixed-parts` changes engine.
withEngine :: Int -> Firmware -> Synth -> Synth
withEngine n e s
  | s.firmware == MixedParts && e `Array.elem` partEngines =
      s { parts = fromMaybe s.parts (Array.modifyAt (n - 1) (_ { engine = e }) s.parts) }
  | otherwise = s

-- | What reaches a part in the module: its sound, and the tween's second
-- | voice, which the tween sets.
moduleSoundParams :: Array String
moduleSoundParams = soundParams <> Tween.engineOwned

-- | Where part `n`'s voice starts, as geode-web's parts start: 1 to 4 on the
-- | yellow bank's slots 1 to 4, 5 to 8 on the red's.
partVoice :: Int -> Tween.Voice
partVoice n = { bank: if n <= 4 then 3 else 1, slot: (n - 1) `mod` 4 }

-- | A part's place in the module, which is the synth's: not its sound.
placeParams :: Array String
placeParams = [ "level", "pan", "voices", "out" ]

-- | A part's param as the module names it: part 3's `timbre` is
-- | `part3.timbre`. Parts count from 1, as geode-web's do.
paramName :: Int -> String -> String
paramName n p = "part" <> show n <> "." <> p

-- | Part `n` of a parts synth as a synth of its engine: its sound, under the
-- | synth's name, with as many voices as the part takes. Any other synth is
-- | itself.
view :: Int -> Synth -> Synth
view n s
  | isParts s.firmware =
      let part = fromMaybe newPart (Array.index s.parts (n - 1))
      in s
           { firmware = part.engine
           , patch = part.patch
           , mod = part.mod
           , preset = part.preset
           , tween = part.tween
           , voices = partVoices n s
           , parts = []
           }
  | otherwise = s

-- | Write an edited view back into part `n` of the synth it was made from.
-- | Its voices are the part's, at most 4. A view put on another engine (a
-- | preset of Opal's chosen for a part of `mixed-parts`) moves the part to
-- | it; a part of `obsidian-parts` stays Obsidian.
unview :: Int -> Synth -> Synth -> Synth
unview n orig v
  | isParts orig.firmware =
      orig
        { parts = fromMaybe orig.parts (Array.updateAt (n - 1) ({ engine: viewEngine n orig v, patch: v.patch, mod: v.mod, preset: v.preset, tween: v.tween } :: Part) orig.parts)
        , patch =
            if v.voices == partVoices n orig then orig.patch
            else Object.insert (paramName n "voices") (toNumber (clamp 1 4 v.voices)) orig.patch
        }
  | otherwise = v

viewEngine :: Int -> Synth -> Synth -> Firmware
viewEngine n orig v = if orig.firmware == MixedParts && v.firmware `Array.elem` partEngines then v.firmware else engineOf orig n

partVoices :: Int -> Synth -> Int
partVoices n s = maybe 1 round (Object.lookup (paramName n "voices") s.patch)

-- | Edit synths through their views: `chosen` says which part of each parts
-- | synth is shown. A synth the edit adds or removes is added or removed; a
-- | parts synth comes back with only its shown part changed.
withViews :: (String -> Int) -> (Array Synth -> Array Synth) -> Array Synth -> Array Synth
withViews chosen edit xs =
  edit (map (\s -> view (chosen s.name) s) xs) <#> \v ->
    case Array.find (\s -> s.name == v.name) xs of
      Just orig | isParts orig.firmware -> unview (chosen v.name) orig v
      _ -> v

-- | Every param the module is set to, by the module's names: the synth's own
-- | patch, and each part's sound under its part's prefix. A part's patch may
-- | hold more of Obsidian than a part takes (a preset made on an Obsidian
-- | synth); only `soundParams` reach the module.
modulePatch :: Synth -> Patch
modulePatch s
  | s.firmware == Obsidian = Tween.effective { bank: 0, slot: 0 } s.patch s.tween
  | isParts s.firmware =
      Object.union (Object.fromFoldable (Array.concat (Array.mapWithIndex (partSound s.firmware) s.parts)))
        (Object.union (placed s) defaultOuts)
  | otherwise = s.patch

-- | The synth's own patch (its parts' places), by the module's names.
placed :: Synth -> Patch
placed s
  | s.firmware == MixedParts = Object.fromFoldable (map (\(Tuple k v) -> Tuple (placeName k) v) (Object.toUnfoldable s.patch :: Array (Tuple String Number)))
  | otherwise = s.patch

-- | `partN.voices`, as the synth keeps it, is `partN.obsidian_voices` on
-- | `mixed-parts`.
placeName :: String -> String
placeName k = case Array.find (\n -> k == paramName n "voices") (Array.range 1 partCount) of
    Just n -> paramName n "obsidian_voices"
    Nothing -> k

-- | Every part on its default output (`defaultOut`), under the synth's own.
defaultOuts :: Patch
defaultOuts = Object.fromFoldable (Array.range 1 partCount <#> \n -> Tuple (paramName n "out") (toNumber (defaultOut n)))

-- | Part `i` (from 0)'s sound, by the names of the module of firmware `f`;
-- | on `mixed-parts`, with the engine it plays.
partSound :: Firmware -> Int -> Part -> Array (Tuple String Number)
partSound f i part =
  let
    n = i + 1
    sound
      | part.engine == Obsidian = Tween.effective (partVoice n) part.patch part.tween
      | otherwise = part.patch
    params = if part.engine == Obsidian then moduleSoundParams else soundParamsOf part.engine
    engine = if f == MixedParts then [ Tuple (paramName n "engine") (engineValue part.engine) ] else []
  in engine <> Array.mapMaybe (\p -> Object.lookup p sound <#> \v -> Tuple (moduleName f part.engine n p) v) params

-- | Every jacked param, by the module's names.
moduleJacks :: Synth -> Array String
moduleJacks s
  | isParts s.firmware = Array.concat (Array.mapWithIndex (\i part -> map (moduleName s.firmware part.engine (i + 1)) (Object.keys part.mod.jacks)) s.parts)
  | otherwise = Object.keys s.mod.jacks

-- | The firmwares' params with each engine's cut down to what a part takes,
-- | for drawing a view: its sheet and its Twister page show only knobs that
-- | sound.
partPanels :: Panels -> Panels
partPanels ps = Array.foldl cut ps partEngines
  where
  cut acc e = Object.insert (firmwareKey e) (Array.filter (\p -> p.name `Array.elem` soundParamsOf e) (paramsOf e ps)) acc

-- | Which part a source's notes play: Odonus's head n (from 0) plays part
-- | n + 1; anything else plays part 1.
partOfSource :: Maybe Int -> Int
partOfSource = case _ of
  Just head | head >= 0 && head < partCount -> head + 1
  _ -> 1

-- | geode-web's parts module has four stereo outputs, and Triggerfish gives
-- | each a bus, so each is a strip in the mixer with its own level and sends
-- | (AC, 2026-12-14: keep the bass out of the reverb).
outputs :: Int
outputs = 4

-- | Where a part sounds until it is told otherwise: parts 1 to 4 on outputs
-- | 1 to 4 (from 0, as the module counts them), so Odonus's four heads each
-- | have a strip; 5 to 8 share them again.
defaultOut :: Int -> Int
defaultOut n = (n - 1) `mod` outputs

-- | The output part `n` sounds on, from 0.
outOf :: Synth -> Int -> Int
outOf s n = maybe (defaultOut n) round (Object.lookup (paramName n "out") s.patch)

-- | A synth's buses in the mix, by name: one, under the synth's own name; a
-- | parts synth's four, `name/1` to `name/4`.
buses :: Synth -> Array String
buses s
  | isParts s.firmware = Array.range 0 (outputs - 1) <#> busOf s.name
  | otherwise = [ s.name ]

-- | The bus a parts synth's output `k` (from 0) sounds into.
busOf :: String -> Int -> String
busOf name k = name <> "/" <> show (k + 1)
