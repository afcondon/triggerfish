-- | **The browser's own voice**: what a page sounds through with nothing
-- | installed (the zero-install taster), and wherever no MIDI port answers.
-- | Vetula's previews and Odonus's unreached heads both play here.
-- |
-- | Two kinds of voice: the FM electric piano in plain Web Audio (AC,
-- | 2026-10-06: "electric piano alone might cover us for MVP in the browser"),
-- | and the Geode synths: Mutable Instruments alt firmwares running as WASM
-- | in an AudioWorklet, each with its patch and pool of voices
-- | (`Triggerfish.Geode`, 2026-12-11).
-- |
-- | The choice is kept in this browser (localStorage), so every page on the
-- | origin plays the same voice and follows a change made on another.
-- |
-- | The audio context is made on the first note, which is always in answer to
-- | a click or a key, as browsers require.
module Vetula.Voice
  ( Note
  , BrowserVoice(..)
  , allVoices
  , voiceKey
  , voiceLabel
  , voiceTitle
  , chosen
  , choose
  , nextVoice
  , MenuItem
  , menu
  , chooseItem
  , play
  ) where

import Prelude

import Data.Array (elemIndex, filter, find, length, (!!))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), stripPrefix)
import Triggerfish.Geode.Firmware (Firmware(..))
import Triggerfish.Geode.Presets as Presets
import Data.Nullable (Nullable, toMaybe)
import Data.Foldable (for_)
import Effect (Effect)
import Triggerfish.Geode as Geode
import Triggerfish.Geode.Synth as Synth
import Triggerfish.Geode.Instruments as Instruments
import Triggerfish.Web as Web

-- | One note: MIDI number, velocity (0–127), when (ms from now) and how long.
type Note = { note :: Int, velocity :: Int, delayMs :: Number, durMs :: Number }

data BrowserVoice = Piano | Geode { name :: String, firmware :: Geode.Firmware }

derive instance Eq BrowserVoice

-- | The piano, then this browser's synths. On the web build
-- | (trigger-fish.app) only the piano: `make static` does not stage
-- | geode-web's `web/` beside the bundles yet, so a synth there would load
-- | nothing and play silence.
allVoices :: Effect (Array BrowserVoice)
allVoices
  | Web.onTheWeb = pure [ Piano ]
  | otherwise = Instruments.load <#> \xs -> [ Piano ] <> map (\s -> Geode { name: s.name, firmware: s.firmware }) xs

-- | The stored spelling: a wire format, so don't change one.
voiceKey :: BrowserVoice -> String
voiceKey = case _ of
  Piano -> "piano"
  Geode g -> "geode:" <> g.name

voiceLabel :: BrowserVoice -> String
voiceLabel = case _ of
  Piano -> "piano"
  Geode g -> g.name

voiceTitle :: BrowserVoice -> String
voiceTitle = case _ of
  Piano -> "the electric piano (Web Audio)"
  Geode g -> "the Geode synth " <> g.name <> ", on " <> Geode.firmwareLabel g.firmware <> ": " <> Geode.firmwareSummary g.firmware

-- | The voice this browser plays. Until one is chosen, Vetula's own synth
-- | (`Geode.Instruments`) where there is one, else the piano.
chosen :: Effect BrowserVoice
chosen = do
  m <- loadVoice
  voices <- allVoices
  let own = find (\v -> voiceKey v == "geode:" <> Instruments.machineName Instruments.Vetula) voices
  pure (fromMaybe (fromMaybe Piano own) (find (\v -> Just (voiceKey v) == m) voices))

-- | Choose the voice, and start loading it if it is a Geode firmware, so its
-- | first note sounds (this is called from the chooser's click).
choose :: BrowserVoice -> Effect Unit
choose v = do
  saveVoice (voiceKey v)
  case v of
    Geode g -> Geode.warm g.name
    Piano -> pure unit

-- | The chooser's cycle: piano, then each synth.
nextVoice :: BrowserVoice -> Effect BrowserVoice
nextVoice v = allVoices <#> \voices ->
  let i = fromMaybe 0 (elemIndex v voices)
  in fromMaybe Piano (voices !! ((i + 1) `mod` length voices))

-- | One entry of the sound menu (AC, 2026-12-14): the piano, Vetula's own
-- | synth on each of its presets (the pads first), or another synth as it
-- | stands. `value` is what `chooseItem` takes back.
type MenuItem = { value :: String, label :: String, group :: String, selected :: Boolean }

-- | The menu as it stands: the voice chosen is the item selected, and on
-- | Vetula's synth, the preset it is on.
menu :: Effect (Array MenuItem)
menu
  | Web.onTheWeb = pure [ { value: "piano", label: "piano", group: "", selected: true } ]
  | otherwise = do
      v <- chosen
      synths <- Instruments.load
      lib <- Presets.load
      let
        ownName = Instruments.machineName Instruments.Vetula
        own = find (\s -> s.name == ownName) synths
        onOwn = voiceKey v == "geode:" <> ownName
        firmware = maybe Obsidian _.firmware own
        sh = Instruments.shelf Instruments.Vetula firmware lib
        current = own >>= _.preset
        preset group p =
          { value: "preset:" <> p.name, label: p.name, group
          , selected: onOwn && current == Just p.name }
        other s =
          { value: "geode:" <> s.name, label: s.name, group: "other synths"
          , selected: voiceKey v == "geode:" <> s.name }
      pure $
        [ { value: "piano", label: "piano", group: "", selected: v == Piano } ]
          <> map (preset "pads") sh.first
          <> map (preset "more on vetula") sh.rest
          <> map other (filter (\s -> s.name /= ownName) synths)

-- | Choose a menu item: the piano, a synth, or a preset on Vetula's synth,
-- | which is made if this browser has none of that name yet.
chooseItem :: String -> Effect BrowserVoice
chooseItem value = case stripPrefix (Pattern "preset:") value of
  Just name -> do
    synths <- Instruments.ensure Instruments.Vetula <$> Instruments.load
    lib <- Presets.load
    let
      ownName = Instruments.machineName Instruments.Vetula
      own = find (\s -> s.name == ownName) synths
    case own of
      Nothing -> pure Piano
      Just s -> do
        for_ (Presets.lookup s.firmware name lib) \p ->
          Synth.save (Instruments.useSound ownName Nothing (Presets.presetSound p) synths)
        Geode.refresh
        let v = Geode { name: ownName, firmware: s.firmware }
        choose v
        pure v
  Nothing -> do
    voices <- allVoices
    let v = fromMaybe Piano (find (\x -> voiceKey x == value) voices)
    choose v
    pure v

play :: Note -> Effect Unit
play n = chosen >>= case _ of
  Piano -> playNote_ n.note n.velocity n.delayMs n.durMs
  Geode g -> Geode.play g.name n

foreign import playNote_ :: Int -> Int -> Number -> Number -> Effect Unit

foreign import loadVoiceImpl :: Effect (Nullable String)

foreign import saveVoice :: String -> Effect Unit

loadVoice :: Effect (Maybe String)
loadVoice = map toMaybe loadVoiceImpl
