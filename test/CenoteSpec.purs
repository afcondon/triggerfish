-- | Cenote's presets (`Triggerfish.Geode.Presets`) and its Twister binding
-- | (`Triggerfish.Geode.Twister`).
module Test.CenoteSpec (runCenoteTests) where

import Prelude

import Data.Array (catMaybes, length, (!!))
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object as Object
import Test.Assert (assert')
import Triggerfish.Geode.Firmware (Firmware(..), firmwareKey)
import Triggerfish.Geode.Modulation (Source(..))
import Triggerfish.Geode.Modulation as Modulation
import Triggerfish.Geode.Panels (Kind(..), ParamSpec)
import Triggerfish.Geode.Presets as Presets
import Triggerfish.Geode.Rack (SynthEdit(..), applyEdit)
import Triggerfish.Geode.Synth (newSynth)
import Triggerfish.Geode.Twister as Tw

knob :: String -> Boolean -> ParamSpec
knob name panel = { name, label: name, kind: Knob, min: 0.0, max: 1.0, step: 0.0, options: [], panel }

runCenoteTests :: Effect Unit
runCenoteTests = do
  log "Cenote: presets and the Twister"
  let
    synth = newSynth "mica" Mica
    glass = { name: "glass", firmware: Mica, patch: Object.singleton "timbre" 0.8, mod: Modulation.none { jacks = Object.singleton "morph" { source: FromLfo 0, amount: -0.5 } } }
    lib = Presets.put glass Presets.defaults
    chosen = applyEdit (UseSound "mica" (Presets.presetSound glass)) [ synth { patch = Object.singleton "harmonics" 0.3 } ]
  assert' "a new synth names init, unedited" (synth.preset == Just "init" && not (Presets.edited lib synth))
  assert' "choosing replaces the whole sound: a param it does not set is gone"
    (map _.patch chosen == [ glass.patch ] && map _.mod chosen == [ glass.mod ] && map _.preset chosen == [ Just "glass" ])
  assert' "a chosen preset reads unedited" (map (Presets.edited lib) chosen == [ false ])
  let turned = applyEdit (SetParam "mica" "timbre" 0.2) chosen
  assert' "a knob moved reads edited" (map (Presets.edited lib) turned == [ true ])
  let jacked = applyEdit (SetJack "mica" "harmonics" (Just { source: FromEnvelope 0, amount: 1.0 })) chosen
  assert' "a jack added reads edited" (map (Presets.edited lib) jacked == [ true ])
  assert' "save over keeps one of the name" (length (Presets.forFirmware Mica (Presets.put glass { patch = Object.empty } lib)) == length (Presets.forFirmware Mica lib))
  assert' "presets belong to their firmware" (isNothing (Presets.lookup Galena "glass" lib) && isJust (Presets.lookup Mica "glass" lib))
  assert' "a synth whose preset is gone is not edited" (not (Presets.edited lib (synth { preset = Just "nothing" })))

  let edits = Presets.put (glass { name = "init", patch = Object.singleton "timbre" 0.1 }) lib
  assert' "restore defaults puts a shipped preset back, and keeps yours"
    (map _.patch (Presets.lookup Mica "init" (Presets.restoreDefaults Mica edits)) == Just Object.empty
      && isJust (Presets.lookup Mica "glass" (Presets.restoreDefaults Mica edits)))
  assert' "wipe leaves only the defaults, and only on its firmware"
    (map _.name (Presets.forFirmware Mica (Presets.wipe Mica edits)) == map _.name (Presets.forFirmware Mica Presets.defaults)
      && length (Presets.wipe Mica edits) == length Presets.defaults)
  assert' "your own presets are counted for the wipe" (Presets.ownCount Mica edits == 1)

  -- the Twister: knobs on the panel first, then beyond it; choices skipped
  let
    panels = Object.singleton (firmwareKey Mica)
      [ knob "beyond" false, knob "timbre" true, { name: "mode", label: "Mode", kind: Choice, min: 0.0, max: 3.0, step: 1.0, options: [], panel: true }, knob "morph" true ]
  assert' "encoders take the panel's knobs first, and no choices" (map _.name (Tw.knobs panels synth) == [ "timbre", "morph", "beyond" ])
  let
    s = synth { patch = Object.singleton "timbre" 1.0, mod = Modulation.none { jacks = Object.fromFoldable [ Tuple "morph" { source: FromLfo 0, amount: 0.0 } ] } }
    at modes i = join (Tw.surface panels modes s !! i)
  assert' "value mode: the ring is the value" (map _.pos (at Map.empty 0) == Just 127)
  assert' "sixteen encoders, three of them used" (length (catMaybes (Tw.surface panels Map.empty s)) == 3)
  assert' "unpatched, amount mode falls back to value" (map _.pos (at (Map.singleton 0 Tw.Amount) 0) == Just 127)
  assert' "an LFO's amount 0 is the top of the ring" (map _.pos (at (Map.singleton 1 Tw.Amount) 1) == Just 64)
  assert' "a push from value goes to amount when patched, source when not"
    (map (map pressMode <<< _.press) (at Map.empty 1) == Just [ Just Tw.Amount ] && map (map pressMode <<< _.press) (at Map.empty 0) == Just [ Just Tw.Choose ])
  where
  join = case _ of
    Just (Just x) -> Just x
    _ -> Nothing
  pressMode = case _ of
    Tw.SetMode _ m -> Just m
    _ -> Nothing
