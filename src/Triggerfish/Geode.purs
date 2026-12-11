-- | **The Geode firmwares as the browser's voice**: Mutable Instruments alt
-- | firmwares (Obsidian and Mica on Plaits, Galena and Calcite on Rings),
-- | compiled to WebAssembly and run in an AudioWorklet by geode-web
-- | (`music/geode-web`, read-only here; its INTERFACE.md is the contract).
-- |
-- | The distribution, geode-web's `web/`, is served at `/geode/` on the page's
-- | own origin (the Atlantis fixture mounts it on :3023), and `Geode.Audio`
-- | imports the loader from there at run time.
-- |
-- | ## One note, one module
-- |
-- | A firmware instance is one module: it holds one pitch, set by a param that
-- | lands at the start of a 128-frame quantum. Two notes sent to one instance in
-- | the same quantum would both strike the second pitch, so a chord collapses to
-- | a unison. Each firmware is therefore a small RACK of identical modules, and
-- | each note goes to the next one round the rack, so a chord's notes land on
-- | different modules and a struck note rings on while the next is played.
-- |
-- | ## The first note loads
-- |
-- | Loading compiles the wasm and starts a worklet, which takes a moment and
-- | needs the AudioContext a gesture made. The first note asked of a firmware
-- | starts that, and is dropped: a late note is worse than a missing one. Call
-- | `warm` from the gesture that chooses the firmware, so the first played note
-- | already sounds.
-- |
-- | AudioWorklet runs only on a secure page: https, or http on localhost. On
-- | `http://<host>:3023` from another machine the load fails, and the page
-- | says so in the console once.
module Triggerfish.Geode
  ( Firmware(..)
  , allFirmwares
  , firmwareKey
  , firmwareFromKey
  , firmwareLabel
  , firmwareSummary
  , Note
  , play
  , warm
  ) where

import Prelude

import Data.Array (find, length, replicate, (!!))
import Data.Either (Either(..))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Traversable (for_, traverse)
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console as Console
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Geode.Audio (At(..), AudioContext, Distribution(..), Instrument, Seconds(..), class Panel)
import Geode.Audio as GA
import Geode.Calcite as Calcite
import Geode.Galena as Galena
import Geode.Mica as Mica
import Geode.Obsidian as Obsidian
import Type.Proxy (Proxy(..))

-- | The firmwares this page can play. A closed type, so a firmware geode-web
-- | does not ship is a build error rather than a silent voice.
data Firmware = Obsidian | Mica | Galena | Calcite

derive instance Eq Firmware

allFirmwares :: Array Firmware
allFirmwares = [ Obsidian, Mica, Galena, Calcite ]

-- | Its name in geode-web, which is also its stored spelling.
firmwareKey :: Firmware -> String
firmwareKey = case _ of
  Obsidian -> "obsidian"
  Mica -> "mica"
  Galena -> "galena"
  Calcite -> "calcite"

firmwareFromKey :: String -> Maybe Firmware
firmwareFromKey k = find (\f -> firmwareKey f == k) allFirmwares

firmwareLabel :: Firmware -> String
firmwareLabel = case _ of
  Obsidian -> "Obsidian"
  Mica -> "Mica"
  Galena -> "Galena"
  Calcite -> "Calcite"

firmwareSummary :: Firmware -> String
firmwareSummary = case _ of
  Obsidian -> "Obsidian (Plaits): 4-operator FM, the yellow bank's Tine"
  Mica -> "Mica (Plaits): a McMullen chord on every note"
  Galena -> "Galena (Rings): wide chords, overlapping tails"
  Calcite -> "Calcite (Rings): resonators in just intonation"

-- | One note: MIDI number, velocity (0–127), when (ms from now) and how long.
-- | The same shape as `Vetula.Voice.Note`. A firmware is struck, not held, so
-- | the length is the firmware's own decay's business and is not used.
type Note = { note :: Int, velocity :: Int, delayMs :: Number, durMs :: Number }

-- | Where geode-web's `web/` is served, on this page's origin.
distribution :: Distribution
distribution = Distribution "/geode/"

-- | How many modules each firmware's rack holds: the polyphony.
rackSize :: Int
rackSize = 4

-- | A firmware's rack, as it stands.
data Rack p
  = Unloaded
  | Loading
  | Failed
  | Ready { modules :: Array (Instrument p), next :: Int }

-- | Every rack, and the one AudioContext they share (48 kHz, as the firmwares'
-- | time constants require). Module-level, as the piano's context is: the
-- | browser voice is called from every page without a handle to pass.
type Racks =
  { context :: Ref (Maybe AudioContext)
  , obsidian :: Ref (Rack Obsidian.Param)
  , mica :: Ref (Rack Mica.Param)
  , galena :: Ref (Rack Galena.Param)
  , calcite :: Ref (Rack Calcite.Param)
  }

racks :: Racks
racks = unsafePerformEffect ado
  context <- Ref.new Nothing
  obsidian <- Ref.new Unloaded
  mica <- Ref.new Unloaded
  galena <- Ref.new Unloaded
  calcite <- Ref.new Unloaded
  in { context, obsidian, mica, galena, calcite }

-- | The shared context, made on first use (always from a gesture's handler or
-- | a scheduler the gesture started), and resumed if the browser suspended it.
context :: Effect AudioContext
context = do
  existing <- Ref.read racks.context
  ctx <- case existing of
    Just c -> pure c
    Nothing -> do
      c <- GA.newAudioContext
      Ref.write (Just c) racks.context
      pure c
  launchAff_ (void (attempt (GA.resume ctx)))
  pure ctx

-- | Start loading a firmware's rack now, so the first note it is asked for
-- | already sounds.
warm :: Firmware -> Effect Unit
warm = case _ of
  Obsidian -> ensure racks.obsidian setupObsidian
  Mica -> ensure racks.mica setupMica
  Galena -> ensure racks.galena setupGalena
  Calcite -> ensure racks.calcite setupCalcite

-- | Play one note on a firmware, at `delayMs` from now.
play :: Firmware -> Note -> Effect Unit
play f n = case f of
  Obsidian -> strike racks.obsidian setupObsidian (plaits Obsidian.Note Obsidian.Level 24 96) n
  Mica -> strike racks.mica setupMica (plaits Mica.Key Mica.Level 36 72) n
  Galena -> strike racks.galena setupGalena (rings Galena.Note) n
  Calcite -> strike racks.calcite setupCalcite (rings Calcite.VOct) n

-- | Load a rack once: Unloaded → Loading → Ready (or Failed, said once).
ensure :: forall p. Panel p => Ref (Rack p) -> (Instrument p -> Aff Unit) -> Effect Unit
ensure ref setup = Ref.read ref >>= case _ of
  Unloaded -> do
    Ref.write Loading ref
    ctx <- context
    launchAff_ do
      result <- attempt do
        modules <- traverse (\_ -> GA.load distribution ctx (Proxy :: Proxy p)) (replicate rackSize unit)
        for_ modules \m -> setup m *> GA.toSpeakers ctx m
        pure modules
      liftEffect case result of
        Right modules -> Ref.write (Ready { modules, next: 0 }) ref
        Left err -> do
          Ref.write Failed ref
          Console.warn ("Geode: could not load a firmware from /geode/ (AudioWorklet needs https or localhost): " <> show err)
  _ -> pure unit

-- | Strike the next module round the rack; a rack still loading drops it.
strike
  :: forall p
   . Panel p
  => Ref (Rack p)
  -> (Instrument p -> Aff Unit)
  -> (Instrument p -> Note -> At -> Effect Unit)
  -> Note
  -> Effect Unit
strike ref setup sound n = Ref.read ref >>= case _ of
  Ready r -> for_ (r.modules !! r.next) \m -> do
    Ref.write (Ready r { next = (r.next + 1) `mod` length r.modules }) ref
    ctx <- context
    Seconds now <- GA.currentTime ctx
    sound m n (At (Seconds (now + 0.01 + max 0.0 n.delayMs / 1000.0)))
  Loading -> pure unit
  Failed -> pure unit
  Unloaded -> ensure ref setup

-- | A Plaits firmware: the pitch on NOTE, the velocity on LEVEL (with TRIG and
-- | LEVEL both patched, LEVEL is the accent), then the trigger.
plaits :: forall p. Panel p => p -> p -> Int -> Int -> Instrument p -> Note -> At -> Effect Unit
plaits noteParam levelParam lo hi m n at = do
  GA.set m noteParam (toNumber (clamp lo hi n.note)) at
  GA.set m levelParam (velocity n) at
  GA.trigger m at

-- | A Rings firmware: the pitch is V/oct above a fixed tonic (±24 semitones),
-- | then the strum. Rings allocates its own voices, so tails overlap within a
-- | module as well as across the rack.
rings :: forall p. Panel p => p -> Instrument p -> Note -> At -> Effect Unit
rings noteParam m n at = do
  GA.set m noteParam (toNumber (clamp (-24) 24 (n.note - ringsTonic))) at
  GA.trigger m at

ringsTonic :: Int
ringsTonic = 60

velocity :: Note -> Number
velocity n = toNumber (clamp 0 127 n.velocity) / 127.0

-- | Each module as loaded: what a cable in TRIG (and LEVEL) would tell it.
setupObsidian :: Instrument Obsidian.Param -> Aff Unit
setupObsidian m = do
  GA.set m Obsidian.TriggerPatched 1.0 Now
  GA.set m Obsidian.LevelPatched 1.0 Now
  -- the yellow bank's everyday voices; slot 3 is Tine
  GA.set m Obsidian.Bank (Obsidian.bank Obsidian.YellowVoices) Now
  GA.set m Obsidian.Slot 2.0 Now

setupMica :: Instrument Mica.Param -> Aff Unit
setupMica m = do
  GA.set m Mica.TriggerPatched 1.0 Now
  GA.set m Mica.LevelPatched 1.0 Now

setupGalena :: Instrument Galena.Param -> Aff Unit
setupGalena m = do
  GA.set m Galena.StrumPatched 1.0 Now
  GA.set m Galena.Tonic (toNumber ringsTonic) Now

setupCalcite :: Instrument Calcite.Param -> Aff Unit
setupCalcite m = do
  GA.set m Calcite.StrumPatched 1.0 Now
  GA.set m Calcite.Tonic (toNumber ringsTonic) Now
