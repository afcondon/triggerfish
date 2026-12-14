-- | **What Vetula sounds through** (AC, 2026-12-14): its own synth, `vetula`
-- | (`Geode.Instruments`), Opal out of the box, a string machine with a voice
-- | and an envelope for every note of a chord.
-- |
-- | In Solo, which is also the static site's mode, that synth is the whole
-- | sound: previews, cards and voices alike, with no MIDI, no piano and no
-- | other choice than Opal's presets. In Atlantis the synth can be Opal or
-- | Obsidian, and the page can preview through a MIDI port instead; the
-- | cards and voices are the rig's to play.
-- |
-- | A `Sink` is where the page's notes go: the synth, or a MIDI port. The
-- | page asks for one and sends; a sink ignores what it cannot use (the synth
-- | has no channels, and its notes end by their length).
module Vetula.Sound
  ( Sink
  , synthSink
  , midiSink
  , MenuItem
  , menu
  , choose
  , ensure
  ) where

import Prelude

import Binnacle.Midi as Midi
import Binnacle.Time (perfNow)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), indexOf, splitAt)
import Effect (Effect)
import Triggerfish.Geode as Geode
import Triggerfish.Geode.Firmware (Firmware(..), firmwareFromKey, firmwareKey, firmwareLabel)
import Triggerfish.Geode.Instruments as Instruments
import Triggerfish.Geode.Presets as Presets
import Triggerfish.Geode.Synth (Synth)
import Triggerfish.Geode.Synth as Synth

type Sink =
  { note :: { channel :: Int, note :: Int, velocity :: Int, delayMs :: Number, durMs :: Number } -> Effect Unit
  , noteAtMs :: { channel :: Int, note :: Int, velocity :: Int, atMs :: Number, durMs :: Number } -> Effect Unit
  -- every note on these channels, now
  , silence :: Array Int -> Effect Unit
  }

ownName :: String
ownName = Instruments.machineName Instruments.Vetula

-- | Vetula's synth.
synthSink :: Sink
synthSink =
  { note: \n -> Geode.play ownName { note: n.note, velocity: n.velocity, delayMs: n.delayMs, durMs: n.durMs }
  , noteAtMs: \n -> do
      now <- perfNow
      Geode.play ownName { note: n.note, velocity: n.velocity, delayMs: n.atMs - now, durMs: n.durMs }
  , silence: \_ -> Geode.silence
  }

-- | A MIDI port, channels 0-based as Binnacle's.
midiSink :: Midi.MidiOut -> Sink
midiSink out =
  { note: Midi.scheduleNote out
  , noteAtMs: Midi.scheduleNoteAtMs out
  , silence: \chs -> for_ chs \ch -> Midi.sendCC out { channel: ch, controller: 123, value: 0 }
  }

-- | The engines Vetula's synth can be: Opal alone in Solo.
engines :: Boolean -> Array Firmware
engines atlantis = if atlantis then [ Opal, Obsidian ] else [ Opal ]

type MenuItem = { value :: String, label :: String, group :: String, selected :: Boolean }

-- | The sound menu: each engine's presets, Vetula's shelf first; the one
-- | Vetula's synth is on, selected. In Solo one engine, so no groups.
menu :: Boolean -> Effect (Array MenuItem)
menu atlantis = do
  synths <- Instruments.load
  lib <- Presets.load
  let
    own = Array.find (\s -> s.name == ownName) synths
    one f =
      let sh = Instruments.shelf Instruments.Vetula f lib
      in map (item f) (sh.first <> sh.rest)
    item f p =
      { value: firmwareKey f <> ":" <> p.name
      , label: p.name
      , group: if atlantis then firmwareLabel f else ""
      , selected: maybe false (\s -> s.firmware == f && s.preset == Just p.name) own
      }
    -- a synth on an engine this mode does not offer (an Obsidian chosen in
    -- Atlantis, heard in Solo) is shown as it is until a sound is chosen
    elsewhere = case own of
      Just s | not (Array.elem s.firmware (engines atlantis)) ->
        [ { value: "", label: firmwareLabel s.firmware <> maybe "" (" \x00b7 " <> _) s.preset, group: "", selected: true } ]
      _ -> []
  pure (elsewhere <> Array.concatMap one (engines atlantis))

-- | Choose `<firmware>:<preset>`: Vetula's synth on that engine and preset,
-- | made anew if the engine changes (a pool of eight where the firmware
-- | needs one).
choose :: String -> Effect Unit
choose value = for_ (indexOf (Pattern ":") value) \i -> do
  let
    key = (splitAt i value).before
    name = (splitAt (i + 1) value).after
  for_ (firmwareFromKey key) \f -> do
    synths <- Instruments.ensure Instruments.Vetula <$> Instruments.load
    lib <- Presets.load
    for_ (Presets.lookup f name lib) \p -> do
      let onEngine = map (\s -> if s.name == ownName && s.firmware /= f then engine f else s) synths
      Synth.save (Instruments.useSound ownName Nothing (Presets.presetSound p) onEngine)
      Geode.refresh
      Geode.warm ownName

engine :: Firmware -> Synth
engine f =
  let s = Synth.newSynth ownName f
  in if f == Obsidian then s { voices = 8 } else s

-- | Vetula's synth among this browser's, saved, so the page always has it.
ensure :: Effect Unit
ensure = do
  synths <- Instruments.load
  let with = Instruments.ensure Instruments.Vetula synths
  when (Array.length with /= Array.length synths) do
    Synth.save with
    Geode.refresh
