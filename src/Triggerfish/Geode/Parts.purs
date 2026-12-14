-- | **A parts synth seen one part at a time** (geode-web's `obsidian-parts`).
-- |
-- | Each part is an Obsidian sound (`Synth.Part`), so Cenote shows the chosen
-- | part as if it were an Obsidian synth: the same sheet, modulation, presets
-- | and Twister page, on a VIEW of the synth, and every edit made to the view
-- | is written back into that part. Nothing that edits a synth needs to know
-- | parts exist.
-- |
-- | Where a part sits (its level, pan and output) and how many voices it
-- | takes are the synth's own patch, as the module names them (`part3.pan`):
-- | a preset is a sound and does not move it.
module Triggerfish.Geode.Parts
  ( soundParams
  , placeParams
  , paramName
  , view
  , unview
  , withViews
  , modulePatch
  , moduleJacks
  , partPanels
  , partOfSource
  ) where

import Prelude

import Data.Array as Array
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Triggerfish.Geode.Firmware (Firmware(..), firmwareKey, isParts)
import Triggerfish.Geode.Panels (Panels, paramsOf)
import Triggerfish.Geode.Synth (Part, Patch, Synth, newPart, partCount)

-- | The params of Obsidian's that a part takes: its sound.
soundParams :: Array String
soundParams = [ "bank", "slot", "harmonics", "timbre", "morph", "decay", "fold", "detune" ]

-- | A part's place in the module, which is the synth's: not its sound.
placeParams :: Array String
placeParams = [ "level", "pan", "voices", "out" ]

-- | A part's param as the module names it: part 3's `timbre` is
-- | `part3.timbre`. Parts count from 1, as geode-web's do.
paramName :: Int -> String -> String
paramName n p = "part" <> show n <> "." <> p

-- | Part `n` of a parts synth as an Obsidian synth: its sound, under the
-- | synth's name, with as many voices as the part takes. Any other synth is
-- | itself.
view :: Int -> Synth -> Synth
view n s
  | isParts s.firmware =
      let part = fromMaybe newPart (Array.index s.parts (n - 1))
      in s
           { firmware = Obsidian
           , patch = part.patch
           , mod = part.mod
           , preset = part.preset
           , voices = partVoices n s
           , parts = []
           }
  | otherwise = s

-- | Write an edited view back into part `n` of the synth it was made from.
-- | Its voices are the part's, at most 4.
unview :: Int -> Synth -> Synth -> Synth
unview n orig v
  | isParts orig.firmware =
      orig
        { parts = fromMaybe orig.parts (Array.updateAt (n - 1) ({ patch: v.patch, mod: v.mod, preset: v.preset } :: Part) orig.parts)
        , patch =
            if v.voices == partVoices n orig then orig.patch
            else Object.insert (paramName n "voices") (toNumber (clamp 1 4 v.voices)) orig.patch
        }
  | otherwise = v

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
  | isParts s.firmware = Object.union (Object.fromFoldable (Array.concat (Array.mapWithIndex partSound s.parts))) s.patch
  | otherwise = s.patch

-- | Part `i` (from 0)'s sound, by the module's names.
partSound :: Int -> Part -> Array (Tuple String Number)
partSound i part =
  Array.mapMaybe (\p -> Object.lookup p part.patch <#> \v -> Tuple (paramName (i + 1) p) v) soundParams

-- | Every jacked param, by the module's names.
moduleJacks :: Synth -> Array String
moduleJacks s
  | isParts s.firmware = Array.concat (Array.mapWithIndex (\i part -> map (paramName (i + 1)) (Object.keys part.mod.jacks)) s.parts)
  | otherwise = Object.keys s.mod.jacks

-- | The firmwares' params with Obsidian's cut down to what a part takes, for
-- | drawing a view: its sheet and its Twister page show only knobs that
-- | sound.
partPanels :: Panels -> Panels
partPanels ps =
  Object.insert (firmwareKey Obsidian) (Array.filter (\p -> p.name `Array.elem` soundParams) (paramsOf Obsidian ps)) ps

-- | Which part a source's notes play: Odonus's head n (from 0) plays part
-- | n + 1; anything else plays part 1.
partOfSource :: Maybe Int -> Int
partOfSource = case _ of
  Just head | head >= 0 && head < partCount -> head + 1
  _ -> 1
