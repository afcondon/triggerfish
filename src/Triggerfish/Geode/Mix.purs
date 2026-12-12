-- | **The Geode synths' mix**: a level and a mute per synth, its sends to two
-- | effects, their returns, a master level, and a limiter before the speakers.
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
-- | ## Sends and returns
-- |
-- | Two send buses, a reverb and a delay (AC, 2026-12-12: mono sends, stereo
-- | returns). Each synth sends to each, post-fader, so its fader and mute
-- | carry its sends with it. A bus sums its sends to mono and feeds its effect,
-- | which returns wet only, in stereo, through the return's level into the
-- | master. The effect is either the browser's own node (a convolver on a
-- | decaying-noise impulse; a delay line with feedback through a low-pass) or
-- | the Geode firmware built for that bus, Halite (Beads' reverb) or Magnetite
-- | (our tape delay), loaded from geode-web. They swap at the same place in
-- | the graph (geode-web's INTERFACE.md, "Effects: sends and returns").
-- |
-- | A Geode effect also has a patch: its params by name, as `firmwares.js`
-- | lists them, set over the firmware's own values; a param taken out of the
-- | patch goes back to the value the firmware started with. Its `tempo` is the
-- | host's: every page playing Geode passes its clock's tempo (Link's, with the
-- | rig up), so Magnetite synced to a division lands on the beat. The delay
-- | starts synced.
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
  , Sends
  , Send(..)
  , Engine(..)
  , Return
  , Mix
  , MixEdit(..)
  , allSends
  , sendKey
  , sendLabel
  , geodeFirmware
  , returnOf
  , sendOf
  , defaultReturn
  , hostOwnedEffectParams
  , applyEffectParams
  , setTempo
  , Master
  , Bus
  , MeterFrame
  , load
  , save
  , onChange
  , strip
  , applyEdit
  , busGain
  , sendGain
  , returnGain
  , masterGain
  , newMaster
  , setLimiter
  , setMasterGain
  , bus
  , setBusGain
  , setSendGain
  , setReturnGain
  , attachEffect
  , useEffect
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
import Data.Nullable (Nullable, notNull, toMaybe)
import Data.Number (log, pow, sqrt)
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Geode.Audio (AudioContext, Instrument)

-- | The two send buses.
data Send = Reverb | Delay

derive instance Eq Send

allSends :: Array Send
allSends = [ Reverb, Delay ]

-- | Its name in the store and in the graph.
sendKey :: Send -> String
sendKey = case _ of
  Reverb -> "reverb"
  Delay -> "delay"

sendLabel :: Send -> String
sendLabel = case _ of
  Reverb -> "reverb"
  Delay -> "delay"

-- | A return's effect: the browser's own node, or the Geode firmware built
-- | for its bus.
data Engine = Plain | Geode

derive instance Eq Engine

-- | The Geode firmware a bus takes, by its name in `firmwares.js`.
geodeFirmware :: Send -> String
geodeFirmware = case _ of
  Reverb -> "halite"
  Delay -> "magnetite"

-- | A synth's send to each bus, in dB; at `minDb` the send is off.
type Sends = { reverb :: Number, delay :: Number }

-- | One synth's place in the mix. 0 dB is the synth as the pool trim leaves it.
type Strip = { levelDb :: Number, mute :: Boolean, sends :: Sends }

-- | A bus's return into the master, and its Geode effect's patch.
type Return = { levelDb :: Number, mute :: Boolean, engine :: Engine, params :: Object Number }

type Mix =
  { masterDb :: Number
  , limiter :: Boolean
  , strips :: Object Strip
  , reverb :: Return
  , delay :: Return
  }

data MixEdit
  = SetLevel String Number
  | ToggleMute String
  | SetSend String Send Number
  | SetReturn Send Number
  | ToggleReturnMute Send
  | SetEngine Send Engine
  | SetEffectParam Send String Number
  | ClearEffectParam Send String
  | SetMaster Number
  | ToggleLimiter

-- | The faders' range, in dB.
minDb :: Number
minDb = -40.0

maxDb :: Number
maxDb = 6.0

-- | A return as the store keeps it: the engine as a flag, and no patch stored
-- | as none.
type StoredReturn = { levelDb :: Number, mute :: Boolean, geode :: Boolean, params :: Nullable (Object Number) }

type Stored =
  { masterDb :: Number
  , limiter :: Boolean
  , strips :: Object Strip
  , reverb :: StoredReturn
  , delay :: StoredReturn
  }

foreign import loadImpl :: Number -> Effect Stored
foreign import saveImpl :: Stored -> Effect Unit

-- | The mix as stored; nothing stored is every synth at 0 dB, unmuted, its
-- | sends off, both returns at 0 dB on their Geode effects, the master at
-- | 0 dB and the limiter on.
load :: Effect Mix
load = loadImpl minDb <#> \st -> st { reverb = fromStored Reverb st.reverb, delay = fromStored Delay st.delay }
  where
  fromStored send rt =
    { levelDb: rt.levelDb, mute: rt.mute, engine: if rt.geode then Geode else Plain
    , params: fromMaybe (defaultReturn send).params (toMaybe rt.params) }

save :: Mix -> Effect Unit
save mix = saveImpl (mix { reverb = toStored mix.reverb, delay = toStored mix.delay })
  where
  toStored rt = { levelDb: rt.levelDb, mute: rt.mute, geode: rt.engine == Geode, params: notNull rt.params }

-- | Call when another page changes the mix.
foreign import onChange :: Effect Unit -> Effect Unit

strip :: String -> Mix -> Strip
strip name mix = fromMaybe { levelDb: 0.0, mute: false, sends: { reverb: minDb, delay: minDb } } (Object.lookup name mix.strips)

-- | A return as nothing stored leaves it: 0 dB, its Geode effect, and the
-- | delay synced to the tempo.
defaultReturn :: Send -> Return
defaultReturn send = { levelDb: 0.0, mute: false, engine: Geode, params }
  where
  params = case send of
    Reverb -> Object.empty
    Delay -> Object.singleton "sync" 1.0

-- | The effect params the host sets, never the patch.
hostOwnedEffectParams :: Array String
hostOwnedEffectParams = [ "tempo" ]

returnOf :: Send -> Mix -> Return
returnOf = case _ of
  Reverb -> _.reverb
  Delay -> _.delay

sendOf :: Send -> Strip -> Number
sendOf = case _ of
  Reverb -> _.sends.reverb
  Delay -> _.sends.delay

applyEdit :: MixEdit -> Mix -> Mix
applyEdit e mix = case e of
  SetLevel name db -> withStrip name _ { levelDb = clamp minDb maxDb db }
  ToggleMute name -> withStrip name \s -> s { mute = not s.mute }
  SetSend name send db -> withStrip name \s -> s { sends = setSend send (clamp minDb 0.0 db) s.sends }
  SetReturn send db -> withReturn send _ { levelDb = clamp minDb maxDb db }
  ToggleReturnMute send -> withReturn send \rt -> rt { mute = not rt.mute }
  SetEngine send engine -> withReturn send _ { engine = engine }
  SetEffectParam send name v -> withReturn send \rt -> rt { params = Object.insert name v rt.params }
  ClearEffectParam send name -> withReturn send \rt -> rt { params = Object.delete name rt.params }
  SetMaster db -> mix { masterDb = clamp minDb maxDb db }
  ToggleLimiter -> mix { limiter = not mix.limiter }
  where
  withStrip name f = mix { strips = Object.insert name (f (strip name mix)) mix.strips }
  withReturn = case _ of
    Reverb -> \f -> mix { reverb = f mix.reverb }
    Delay -> \f -> mix { delay = f mix.delay }
  setSend = case _ of
    Reverb -> \db ss -> ss { reverb = db }
    Delay -> \db ss -> ss { delay = db }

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

-- | A synth's send to a bus, taken after its fader: off at `minDb`.
sendGain :: Mix -> String -> Send -> Number
sendGain mix name send =
  let db = sendOf send (strip name mix)
  in if db <= minDb then 0.0 else gainOfDb db

-- | A bus's return into the master.
returnGain :: Mix -> Send -> Number
returnGain mix send =
  let rt = returnOf send mix
  in if rt.mute then 0.0 else gainOfDb rt.levelDb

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
foreign import setSendGainImpl :: Master -> Bus -> String -> Number -> Effect Unit
foreign import setReturnGainImpl :: Master -> String -> Number -> Effect Unit
foreign import attachEffectImpl :: forall p. Master -> String -> Instrument p -> Effect Unit
foreign import useEffectImpl :: Master -> String -> Boolean -> Effect Boolean
foreign import applyEffectParamsImpl :: Master -> String -> Array String -> Object Number -> Effect Unit
foreign import setTempoImpl :: Master -> Number -> Effect Unit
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

-- | A synth's send to a bus, from after its fader.
setSendGain :: Master -> Bus -> Send -> Number -> Effect Unit
setSendGain m b send = setSendGainImpl m b (sendKey send)

setReturnGain :: Master -> Send -> Number -> Effect Unit
setReturnGain m send = setReturnGainImpl m (sendKey send)

-- | Give a bus its loaded Geode effect, to be used when its engine is Geode.
attachEffect :: forall p. Master -> Send -> Instrument p -> Effect Unit
attachEffect m send = attachEffectImpl m (sendKey send)

-- | Put an engine's node on a bus, between its sends and its return. Geode
-- | before its firmware is attached keeps the plain node, and answers false.
useEffect :: Master -> Send -> Engine -> Effect Boolean
useEffect m send engine = useEffectImpl m (sendKey send) (engine == Geode)

-- | Set a bus's attached Geode effect to its patch: each param in it, and the
-- | firmware's starting value for each not, the host's own excepted.
applyEffectParams :: Master -> Send -> Object Number -> Effect Unit
applyEffectParams m send = applyEffectParamsImpl m (sendKey send) hostOwnedEffectParams

-- | The tempo every Geode effect with a `tempo` follows, now and when loaded.
setTempo :: Master -> Number -> Effect Unit
setTempo = setTempoImpl

-- | Sound a module into a bus (in place of `Geode.Audio.toSpeakers`).
connect :: forall p. Instrument p -> Bus -> Effect Unit
connect = connectImpl

-- | Start reporting this page's meters, ten times a second while it sounds.
startMeters :: Master -> Effect Unit
startMeters = startMetersImpl

-- ── the meters ──────────────────────────────────────────────────────────────

-- | One page's report: each synth's peak, each return's and the master's
-- | (linear, 1 = full scale), and how far the limiter is pulling down (dB, 0
-- | or less).
type MeterFrame =
  { page :: String
  , synths :: Array { name :: String, peak :: Number }
  , returns :: Array { name :: String, peak :: Number }
  , master :: Number
  , reduction :: Number
  }

foreign import onMetersImpl :: (MeterFrame -> Effect Unit) -> Effect (Effect Unit)

-- | Listen for every page's meters; returns the way to stop.
onMeters :: (MeterFrame -> Effect Unit) -> Effect (Effect Unit)
onMeters = onMetersImpl
