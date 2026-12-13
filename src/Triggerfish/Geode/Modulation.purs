-- | **A synth's modulation**: its LFOs and envelopes, and the jacks that
-- | patch them to its knobs (docs/kb/plans/cenote.md). Stored with the synth,
-- | so every page that plays it plays it modulated.
-- |
-- | The sources are Selene's own: an LFO is a `ModSlot` sampled by `lfoAt`,
-- | an envelope an `EnvSlot` played by `envAt`. An LFO is one oscillator for
-- | the synth's whole pool, each voice offset by `spread` of a cycle; an
-- | envelope is per voice, from that voice's own note.
-- |
-- | A jack is one cable, as on the hardware: a knob takes one source, and
-- | moves by `amount` (-1..1) of the source across half its range, either way
-- | from where the knob is set.
module Triggerfish.Geode.Modulation
  ( Modulation
  , Lfo
  , Source(..)
  , Jack
  , Strike
  , none
  , defaultLfo
  , onlyWave
  , defaultEnvelope
  , lfoCount
  , envelopeCount
  , sourceKey
  , sourceOfKey
  , sourceLabel
  , allSources
  , sourceAt
  , jackValue
  , hasJacks
  , Stored
  , StoredLfo
  , encode
  , decode
  ) where

import Prelude

import Data.Array ((!!))
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (floor)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Reef.Selene.Envelope as Env
import Reef.Selene.Model (EnvSlot, LfoWave(..), ModSlot, defaultEnvSlot, lfoAt, waveName, waveOfName)

type Lfo = { slot :: ModSlot, tempo :: Boolean, spread :: Number }

data Source = FromLfo Int | FromEnvelope Int

derive instance Eq Source

type Jack = { source :: Source, amount :: Number }

type Modulation = { lfos :: Array Lfo, envelopes :: Array EnvSlot, jacks :: Object Jack }

-- | One voice's note, as its envelopes play it: when it began (AudioContext
-- | seconds), and its part in the envelope.
type Strike = { at :: Number, strike :: Env.Strike }

-- | A fixed few, like a module's (AC, 2026-12-12: two and two to start).
lfoCount :: Int
lfoCount = 2

envelopeCount :: Int
envelopeCount = 2

-- | A slow sine, free-running.
defaultLfo :: Lfo
defaultLfo =
  { slot: { rate: 0.5, phase: 0.0, level: 0.0, sin: 1.0, sqr: 0.0, tri: 0.0, saw: 0.0, rnd: 0.0, nse: 0.0, wave: WaveSin }
  , tempo: false
  , spread: 0.0
  }

-- | A pluck: quick up, down over half a second, no sustain.
-- | A slot playing one shape at full swing, as Selene's shape buttons do.
onlyWave :: LfoWave -> ModSlot -> ModSlot
onlyWave w sl =
  sl { wave = w, sin = amp WaveSin, sqr = amp WaveSqr, tri = amp WaveTri, saw = amp WaveSaw, rnd = amp WaveRnd, nse = amp WaveNse }
  where
  amp x = if x == w then 1.0 else 0.0

defaultEnvelope :: EnvSlot
defaultEnvelope = defaultEnvSlot { attack = 2, decay = 64, sustain = 0, release = 24, timeRange = 1 }

-- | Nothing patched: the sources there to patch, and no jacks.
none :: Modulation
none = { lfos: Array.replicate lfoCount defaultLfo, envelopes: Array.replicate envelopeCount defaultEnvelope, jacks: Object.empty }

hasJacks :: Modulation -> Boolean
hasJacks m = not (Object.isEmpty m.jacks)

allSources :: Array Source
allSources = map FromLfo (Array.range 0 (lfoCount - 1)) <> map FromEnvelope (Array.range 0 (envelopeCount - 1))

-- | Its stored spelling: `lfo1`, `env2`.
sourceKey :: Source -> String
sourceKey = case _ of
  FromLfo i -> "lfo" <> show (i + 1)
  FromEnvelope i -> "env" <> show (i + 1)

sourceOfKey :: String -> Maybe Source
sourceOfKey k = Array.find (\s -> sourceKey s == k) allSources

sourceLabel :: Source -> String
sourceLabel = case _ of
  FromLfo i -> "LFO " <> show (i + 1)
  FromEnvelope i -> "Env " <> show (i + 1)

-- | A source's value for voice `voice` at AudioContext time `t` (seconds),
-- | in about -1..1. `bpm` is the page's tempo, for a tempo-locked LFO, which
-- | counts `rate` cycles a beat; a free one counts them a second. An
-- | envelope with no note on its voice is at rest.
sourceAt :: Modulation -> { bpm :: Number, voice :: Int, strike :: Maybe Strike } -> Number -> Source -> Number
sourceAt m ctx t = case _ of
  FromLfo i -> maybe 0.0 lfo (m.lfos !! i)
  FromEnvelope i -> case m.envelopes !! i, ctx.strike of
    Just env, Just s -> Env.envAt env s.strike ((t - s.at) * 1000.0)
    _, _ -> 0.0
  where
  lfo l =
    let
      units = if l.tempo then t * ctx.bpm / 60.0 else t
      cycles = units * l.slot.rate + l.spread * Int.toNumber ctx.voice
    in lfoAt l.slot cycles (Int.floor (floor (t * 100.0)))

-- | A knob's value under its jack: where it is set, moved by the source
-- | across half its range, held inside the range.
jackValue :: { lo :: Number, hi :: Number, base :: Number } -> Jack -> Number -> Number
jackValue r jack src = clamp r.lo r.hi (r.base + jack.amount * src * (r.hi - r.lo) / 2.0)

-- ---------------------------------------------------------------------------
-- Stored
-- ---------------------------------------------------------------------------

type StoredLfo =
  { rate :: Number, phase :: Number, level :: Number, sin :: Number, sqr :: Number, tri :: Number
  , saw :: Number, rnd :: Number, nse :: Number, wave :: String, tempo :: Boolean, spread :: Number }

type Stored = { lfos :: Array StoredLfo, envelopes :: Array EnvSlot, jacks :: Object { source :: String, amount :: Number } }

encode :: Modulation -> Stored
encode m =
  { lfos: m.lfos <#> \l ->
      { rate: l.slot.rate, phase: l.slot.phase, level: l.slot.level, sin: l.slot.sin, sqr: l.slot.sqr, tri: l.slot.tri
      , saw: l.slot.saw, rnd: l.slot.rnd, nse: l.slot.nse, wave: waveName l.slot.wave, tempo: l.tempo, spread: l.spread }
  , envelopes: m.envelopes
  , jacks: m.jacks <#> \j -> { source: sourceKey j.source, amount: j.amount }
  }

-- | A stored modulation, filled out to the fixed count: a missing source is
-- | its default, and a jack naming no source is dropped.
decode :: Stored -> Modulation
decode s =
  { lfos: fill lfoCount defaultLfo (s.lfos <#> \l ->
      { slot: { rate: l.rate, phase: l.phase, level: l.level, sin: l.sin, sqr: l.sqr, tri: l.tri, saw: l.saw, rnd: l.rnd, nse: l.nse
              , wave: fromMaybe WaveSin (waveOfName l.wave) }
      , tempo: l.tempo, spread: l.spread })
  , envelopes: fill envelopeCount defaultEnvelope s.envelopes
  , jacks: Object.fromFoldable (Array.mapMaybe (\(Tuple k j) -> map (\src -> Tuple k { source: src, amount: j.amount }) (sourceOfKey j.source)) (Object.toUnfoldable s.jacks :: Array _))
  }
  where
  fill :: forall a. Int -> a -> Array a -> Array a
  fill n d xs = Array.take n (xs <> Array.replicate n d)
