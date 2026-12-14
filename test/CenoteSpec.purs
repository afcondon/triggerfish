-- | Cenote's presets (`Triggerfish.Geode.Presets`) and its Twister binding
-- | (`Triggerfish.Geode.Twister`).
module Test.CenoteSpec (runCenoteTests) where

import Prelude

import Data.Array (catMaybes, length, (!!))
import Data.Array as Array
import Data.String as String
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object as Object
import Test.Assert (assert')
import Triggerfish.Geode.Firmware (Firmware(..), firmwareKey, ownsVoices)
import Triggerfish.Geode.Modulation (Source(..))
import Triggerfish.Geode.Modulation as Modulation
import Triggerfish.Geode.Panels (Kind(..), ParamSpec)
import Triggerfish.Geode.Parts as Parts
import Triggerfish.Geode.Instruments as Instruments
import Triggerfish.Routing.Model as RM
import Triggerfish.Geode.Tween as Tween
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
    glass = { name: "glass", firmware: Mica, patch: Object.singleton "timbre" 0.8, mod: Modulation.none { jacks = Object.singleton "morph" { source: FromLfo 0, amount: -0.5 } }, tween: Nothing }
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

  -- a parts synth, edited one part at a time through its view
  log "Cenote: a parts synth's parts"
  let
    quartet = newSynth "q" ObsidianParts
    other = newSynth "obsidian" Obsidian
    throughPart n e = Parts.withViews (const n) (applyEdit e) [ quartet, other ]
    partPatch n xs = map _.patch (Array.head xs >>= \q -> q.parts !! (n - 1))
  assert' "a new parts synth has eight parts, from no preset, as one module" (length quartet.parts == 8 && quartet.voices == 1 && isNothing quartet.preset)
  assert' "an edit lands in the shown part only"
    (partPatch 3 (throughPart 3 (SetParam "q" "timbre" 0.7)) == Just (Object.singleton "timbre" 0.7)
      && partPatch 1 (throughPart 3 (SetParam "q" "timbre" 0.7)) == Just Object.empty
      && map _.patch (Array.head (throughPart 3 (SetParam "q" "timbre" 0.7))) == Just quartet.patch)
  assert' "a synth without parts is edited as itself"
    (map _.patch (throughPart 3 (SetParam "obsidian" "timbre" 0.7)) !! 1 == Just (Object.insert "timbre" 0.7 other.patch))
  assert' "adding and removing synths passes through the views"
    (length (throughPart 2 (AddSynth Mica)) == 3 && map _.name (throughPart 2 (RemoveSynth "q")) == [ "obsidian" ])
  let
    tine = { name: "tine", firmware: Obsidian, patch: Object.fromFoldable [ Tuple "bank" 3.0, Tuple "timbre" 0.4, Tuple "waveform" 1.0 ], mod: Modulation.none, tween: Nothing }
    olib = Presets.put tine Presets.defaults
    chose = Parts.withViews (const 2) (applyEdit (UseSound "q" (Presets.presetSound tine))) [ quartet ]
  assert' "an Obsidian preset chosen on a part is that part's, unedited"
    (map (\q -> map _.preset (q.parts !! 1)) (Array.head chose) == Just (Just (Just "tine"))
      && map (Presets.edited olib <<< Parts.view 2) chose == [ false ])
  assert' "the module hears a part's sound under its prefix, and none of Obsidian it lacks"
    (map (Array.filter (\k -> not (String.contains (String.Pattern ".out") k)) <<< Object.keys <<< Parts.modulePatch) chose == [ [ "part2.bank", "part2.timbre" ] ])
  assert' "parts 1 to 4 sound on outputs 1 to 4 by default, 5 to 8 on them again"
    (map (Parts.outOf quartet) [ 1, 2, 3, 4, 5, 8 ] == [ 0, 1, 2, 3, 0, 3 ]
      && Object.lookup "part3.out" (Parts.modulePatch quartet) == Just 2.0)
  assert' "a part sent elsewhere sounds there, and the module is told"
    (let moved = quartet { patch = Object.singleton "part3.out" 0.0 }
     in Parts.outOf moved 3 == 0 && Object.lookup "part3.out" (Parts.modulePatch moved) == Just 0.0)
  assert' "a parts synth has a bus per output; any other synth one, by its name"
    (Parts.buses quartet == [ "q/1", "q/2", "q/3", "q/4" ] && Parts.buses other == [ "obsidian" ])
  assert' "a part's voices are the synth's patch, at most four"
    (map (Object.lookup "part2.voices" <<< _.patch) (Parts.withViews (const 2) (applyEdit (SetVoices "q" 7)) [ quartet ]) == [ Just 4.0 ])
  let jackedPart = Parts.withViews (const 4) (applyEdit (SetJack "q" "morph" (Just { source: FromLfo 0, amount: 0.5 }))) [ quartet ]
  assert' "a part's jacks are the module's, under its prefix" (map Parts.moduleJacks jackedPart == [ [ "part4.morph" ] ])
  -- tweening one Obsidian sound into another
  log "Cenote: the tween"
  let
    a = Object.fromFoldable [ Tuple "bank" 3.0, Tuple "slot" 2.0, Tuple "timbre" 0.2, Tuple "tween" 0.0 ]
    sameVoice = { name: "b", patch: Object.fromFoldable [ Tuple "bank" 3.0, Tuple "slot" 2.0, Tuple "timbre" 0.8, Tuple "morph" 0.6 ] }
    otherVoice = sameVoice { patch = Object.insert "bank" 1.0 sameVoice.patch }
    tweenAt t to = Tween.effective { bank: 0, slot: 0 } (Object.insert "tween" t a) (Just to)
  assert' "with no target a sound is itself" (Tween.effective { bank: 0, slot: 0 } a Nothing == a)
  assert' "at 0 the knobs are the sound's own, unset ones at the firmware's"
    (Object.lookup "timbre" (tweenAt 0.0 sameVoice) == Just 0.2 && Object.lookup "morph" (tweenAt 0.0 sameVoice) == Just 0.0)
  assert' "at 1 they are the target's" (Object.lookup "timbre" (tweenAt 1.0 sameVoice) == Just 0.8 && Object.lookup "morph" (tweenAt 1.0 sameVoice) == Just 0.6)
  assert' "half way, half way" (Object.lookup "timbre" (tweenAt 0.5 sameVoice) == Just 0.5)
  assert' "the same voice at both ends takes no second voice" (Object.lookup "bank_b" (tweenAt 0.5 sameVoice) == Just 0.0)
  assert' "another voice is the second voice, its bank counted from 1"
    (Object.lookup "bank_b" (tweenAt 0.5 otherVoice) == Just 2.0 && Object.lookup "slot_b" (tweenAt 0.5 otherVoice) == Just 2.0)
  assert' "a moving tween moves only the knobs that differ" (Tween.moving a sameVoice == [ "timbre", "morph" ])
  let
    tweened = Parts.withViews (const 2) (applyEdit (SetTween "q" (Just otherVoice))) [ quartet ]
  assert' "a part tweens on its own, its second voice under its prefix"
    (map (Object.lookup "part2.bank_b" <<< Parts.modulePatch) tweened == [ Just 2.0 ]
      && map (Object.lookup "part1.bank_b" <<< Parts.modulePatch) tweened == [ Nothing ])
  assert' "a part whose voice is unset starts from the part's own (part 2: yellow, slot 2)"
    (Parts.partVoice 2 == { bank: 3, slot: 1 } && Parts.partVoice 6 == { bank: 1, slot: 1 })
  assert' "Odonus head n plays part n + 1; anything else part 1"
    (map Parts.partOfSource [ Just 0, Just 3, Nothing, Just 9 ] == [ 1, 4, 1, 1 ])

  log "Cenote: each machine's own synth"
  let
    named = map _.name Instruments.defaults
    vetula = Array.find (\x -> x.name == "vetula") Instruments.defaults
    tbl = RM.defaultTableFor [ "IAC Driver Tidal" ]
    legsOf src = map _.dest (RM.legsFor tbl src)
  assert' "a browser starts with odonus, vetula, balistes and melichthys's strings"
    (named == map Instruments.machineName [ Instruments.Odonus, Instruments.Vetula, Instruments.Balistes, Instruments.Melichthys ])
  assert' "odonus is mixed parts, vetula an Opal, balistes the kit, melichthys an Opal"
    (map _.firmware Instruments.defaults == [ MixedParts, Opal, ObsidianKit, Opal ])
  assert' "melichthys holds the ground on Opal's low strings"
    ((Array.last Instruments.defaults >>= _.preset) == Just "low strings")
  assert' "vetula starts on Opal's strings"
    ((vetula >>= _.preset) == Just "strings")
  assert' "on Opal, Vetula's shelf is every sound"
    (map _.name (Instruments.shelf Instruments.Vetula Opal Presets.defaults).first == [ "init", "strings", "low strings", "choir", "glass organ", "slow swell" ])
  assert' "a first-run table plays Odonus's heads on odonus and the lanes on balistes"
    ( legsOf (RM.SOdonusHead 2) == [ RM.DGeode { synth: "odonus" } ]
        && legsOf (RM.SDrumLane 0) == [ RM.DGeode { synth: "balistes" } ] )
  assert' "the rig's table is still Ableton's channels"
    (Array.head (map _.dest (RM.legsFor (RM.rigTableFor [ "IAC Driver Tidal" ]) (RM.SOdonusHead 0)))
      == Just (RM.DMidi { port: "IAC Driver Tidal", channel: 1 }))
  assert' "ensure adds a machine's synth once, and leaves a synth of that name alone"
    ( length (Instruments.ensure Instruments.Odonus []) == 1
        && Instruments.ensure Instruments.Odonus [ newSynth "odonus" Mica ] == [ newSynth "odonus" Mica ] )
  let
    shelfV = Instruments.shelf Instruments.Vetula Obsidian Presets.defaults
    shelfO = Instruments.shelf Instruments.Odonus Obsidian Presets.defaults
  assert' "Vetula's shelf is the pads, Odonus's the rest"
    ( map _.name shelfV.first == [ "pad: warm", "pad: strings", "pad: hollow", "pad: glass" ]
        && Array.elem "pluck" (map _.name shelfO.first) && not (Array.elem "pad: warm" (map _.name shelfO.first)) )
  let
    pluck = Presets.lookup Obsidian "pluck" Presets.defaults
    onPart3 = map (\p -> Instruments.useSound "odonus" (Just 3) (Presets.presetSound p) Instruments.defaults) pluck
    partPreset n xs = Array.find (\x -> x.name == "odonus") xs >>= \x -> x.parts !! (n - 1) >>= _.preset
  assert' "Opal gives notes to its voices itself: one module, no pool; five starters and init"
    ( (newSynth "opal" Opal).voices == 1 && ownsVoices Opal && not (ownsVoices Obsidian)
        && map _.name (Presets.forFirmware Opal Presets.defaults) == [ "init", "strings", "low strings", "choir", "glass organ", "slow swell" ] )
  assert' "a preset chosen for head III lands on part 3 alone"
    ( (onPart3 >>= partPreset 3) == Just "pluck" && (onPart3 >>= partPreset 2) == Nothing )

  log "Cenote: mixed parts, an engine a part"
  let
    strings = Presets.lookup Opal "strings" Presets.defaults
    marimba = Presets.lookup Beryl "marimba" Presets.defaults
    mixed = newSynth "odonus" MixedParts
    onOpal = map (\p -> Instruments.useEngineSound "odonus" 2 Opal (Presets.presetSound p) [ mixed ]) strings
    engineOfPart n xs = Array.head xs <#> \x -> Parts.engineOf x n
    patchOf xs = maybe Object.empty Parts.modulePatch (Array.head xs)
    oldParts = newSynth "op" ObsidianParts
    stayed = map (\p -> Instruments.useEngineSound "op" 2 Opal (Presets.presetSound p) [ oldParts ]) strings
    voiced = mixed { patch = Object.insert "part3.voices" 2.0 mixed.patch }
  assert' "a part takes an Opal sound and moves to Opal; the others stay Obsidian"
    ( (onOpal >>= engineOfPart 2) == Just Opal && (onOpal >>= engineOfPart 1) == Just Obsidian )
  assert' "the module hears the part's engine and its sound under the engine's names"
    ( let
        both = do
          xs <- onOpal
          pl <- pluck
          pure (Instruments.useEngineSound "odonus" 1 Obsidian (Presets.presetSound pl) xs)
        mp = maybe Object.empty patchOf both
      in Object.lookup "part2.engine" mp == Just 2.0
          && Object.lookup "part2.opal_registration" mp == Just 0.5
          && Object.lookup "part1.engine" mp == Just 0.0
          && Object.lookup "part1.obsidian_timbre" mp == Just 0.3
          && isNothing (Object.lookup "part2.obsidian_timbre" mp)
          && isNothing (Object.lookup "part1.timbre" mp) )
  assert' "a part's voices are Obsidian's on mixed parts, and keep their name on obsidian-parts"
    ( Object.lookup "part3.obsidian_voices" (Parts.modulePatch voiced) == Just 2.0
        && Object.lookup "part3.voices" (Parts.modulePatch (oldParts { patch = Object.insert "part3.voices" 2.0 oldParts.patch })) == Just 2.0 )
  assert' "a part of obsidian-parts stays Obsidian whatever it is given"
    ((stayed >>= engineOfPart 2) == Just Obsidian)
  assert' "a part on Beryl names its sound beryl_"
    ( let xs = map (\p -> Instruments.useEngineSound "odonus" 4 Beryl (Presets.presetSound p) [ mixed ]) marimba
      in (xs >>= \ys -> Object.lookup "part4.beryl_damping" (patchOf ys)) == Just 0.35 )
  assert' "Beryl has a starter per resonator, and init"
    (map _.name (Presets.forFirmware Beryl Presets.defaults) == [ "init", "marimba", "bell", "string", "sympathetic", "fm voice", "string and reverb" ])
  assert' "on mixed parts, Odonus's shelf on another engine is everything"
    (length (Instruments.shelf Instruments.Odonus Opal Presets.defaults).first == 6)
  where
  join = case _ of
    Just (Just x) -> Just x
    _ -> Nothing
  pressMode = case _ of
    Tw.SetMode _ m -> Just m
    _ -> Nothing
