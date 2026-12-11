-- | **The Geode synths' mix**: a level and a mute per synth, a master level,
-- | and a limiter before the speakers.
-- |
-- | Every module of a synth sounds into that synth's bus; the buses sum into
-- | the master, which goes through the limiter to the speakers. Without them
-- | every module went straight to the speakers, and a busy pattern on four
-- | synths summed past full scale and clipped.
-- |
-- | A synth's bus is also trimmed, by a fixed 12 dB of headroom and by its
-- | pool, 1/√voices: the firmwares run hot (one Obsidian voice at full
-- | velocity peaks near full scale), and voices that sound together add. Four
-- | four-voice synths struck hard at once summed to +13.9 dBFS before the mix
-- | existed (measured 2026-12-11). The level the mixer shows is on top of both.
-- |
-- | The limiter is a compressor (−6 dB, 20:1, 1 ms) and a tanh soft clip after
-- | it, since the browser's compressor lets a transient through.
-- |
-- | The mix is stored where every page of the origin reads it, like the synths
-- | (`Triggerfish.Geode.Synth`): the Dashboard's mixer edits it, and each page
-- | playing Geode applies it as it changes. Each such page has its own audio
-- | context, so its own master and limiter; it reports its meters over a
-- | BroadcastChannel, and the mixer shows them.
module Triggerfish.Geode.Mix
  ( Strip
  , Mix
  , MixEdit(..)
  , Master
  , Bus
  , MeterFrame
  , load
  , save
  , onChange
  , strip
  , applyEdit
  , busGain
  , masterGain
  , newMaster
  , setLimiter
  , setMasterGain
  , bus
  , setBusGain
  , connect
  , startMeters
  , onMeters
  , dbOfGain
  , minDb
  , maxDb
  ) where

import Prelude

import Data.Int (toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (log, pow, sqrt)
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Geode.Audio (AudioContext, Instrument)

-- | One synth's place in the mix. 0 dB is the synth as the pool trim leaves it.
type Strip = { levelDb :: Number, mute :: Boolean }

type Mix = { masterDb :: Number, limiter :: Boolean, strips :: Object Strip }

data MixEdit
  = SetLevel String Number
  | ToggleMute String
  | SetMaster Number
  | ToggleLimiter

-- | The faders' range, in dB.
minDb :: Number
minDb = -40.0

maxDb :: Number
maxDb = 6.0

foreign import loadImpl :: Effect Mix
foreign import saveImpl :: Mix -> Effect Unit

-- | The mix as stored; nothing stored is every synth at 0 dB, unmuted, the
-- | master at 0 dB and the limiter on.
load :: Effect Mix
load = loadImpl

save :: Mix -> Effect Unit
save = saveImpl

-- | Call when another page changes the mix.
foreign import onChange :: Effect Unit -> Effect Unit

strip :: String -> Mix -> Strip
strip name mix = fromMaybe { levelDb: 0.0, mute: false } (Object.lookup name mix.strips)

applyEdit :: MixEdit -> Mix -> Mix
applyEdit e mix = case e of
  SetLevel name db -> withStrip name _ { levelDb = clamp minDb maxDb db }
  ToggleMute name -> withStrip name \s -> s { mute = not s.mute }
  SetMaster db -> mix { masterDb = clamp minDb maxDb db }
  ToggleLimiter -> mix { limiter = not mix.limiter }
  where
  withStrip name f = mix { strips = Object.insert name (f (strip name mix)) mix.strips }

gainOfDb :: Number -> Number
gainOfDb db = pow 10.0 (db / 20.0)

dbOfGain :: Number -> Number
dbOfGain g = if g <= 0.0 then -120.0 else 20.0 * log g / log 10.0

-- | A synth's bus gain: its level, muted to nothing, trimmed by its pool.
busGain :: Mix -> { name :: String, voices :: Int } -> Number
busGain mix s =
  let st = strip s.name mix
  in if st.mute then 0.0 else gainOfDb (st.levelDb + headroomDb) / sqrt (toNumber (max 1 s.voices))

-- | The fixed headroom every synth's bus leaves.
headroomDb :: Number
headroomDb = -12.0

masterGain :: Mix -> Number
masterGain mix = gainOfDb mix.masterDb

-- ── the nodes ───────────────────────────────────────────────────────────────

-- | A page's master: its gain, its limiter, its meter, and its synths' buses.
foreign import data Master :: Type

-- | One synth's bus.
foreign import data Bus :: Type

foreign import masterImpl :: AudioContext -> Effect Master
foreign import setLimiterImpl :: Master -> Boolean -> Effect Unit
foreign import setMasterGainImpl :: Master -> Number -> Effect Unit
foreign import busImpl :: Master -> String -> Effect Bus
foreign import setBusGainImpl :: Master -> Bus -> Number -> Effect Unit
foreign import connectImpl :: forall p. Instrument p -> Bus -> Effect Unit
foreign import startMetersImpl :: Master -> Effect Unit

-- | Make a page's master, on the speakers, with the limiter in.
newMaster :: AudioContext -> Effect Master
newMaster = masterImpl

setLimiter :: Master -> Boolean -> Effect Unit
setLimiter = setLimiterImpl

setMasterGain :: Master -> Number -> Effect Unit
setMasterGain = setMasterGainImpl

-- | A synth's bus, made on first asking.
bus :: Master -> String -> Effect Bus
bus = busImpl

setBusGain :: Master -> Bus -> Number -> Effect Unit
setBusGain = setBusGainImpl

-- | Sound a module into a bus (in place of `Geode.Audio.toSpeakers`).
connect :: forall p. Instrument p -> Bus -> Effect Unit
connect = connectImpl

-- | Start reporting this page's meters, ten times a second while it sounds.
startMeters :: Master -> Effect Unit
startMeters = startMetersImpl

-- ── the meters ──────────────────────────────────────────────────────────────

-- | One page's report: each synth's peak and the master's (linear, 1 = full
-- | scale), and how far the limiter is pulling down (dB, 0 or less).
type MeterFrame =
  { page :: String
  , synths :: Array { name :: String, peak :: Number }
  , master :: Number
  , reduction :: Number
  }

foreign import onMetersImpl :: (MeterFrame -> Effect Unit) -> Effect (Effect Unit)

-- | Listen for every page's meters; returns the way to stop.
onMeters :: (MeterFrame -> Effect Unit) -> Effect (Effect Unit)
onMeters = onMetersImpl
