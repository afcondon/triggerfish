-- | **The Geode firmwares, the pages' own sound**: Mutable Instruments alt
-- | firmwares (Obsidian and Mica on Plaits; Galena, Calcite and Opal on Rings),
-- | compiled to WebAssembly and run in an AudioWorklet by geode-web
-- | (`music/geode-web`, read-only here; its INTERFACE.md is the contract).
-- |
-- | The distribution, geode-web's `web/`, is served at `/geode/` on the page's
-- | own origin (the Atlantis fixture mounts it on :3023), and `Geode.Audio`
-- | imports the loader from there at run time.
-- |
-- | ## Synths: one note, one module
-- |
-- | What is played is a SYNTH (`Triggerfish.Geode.Synth`): a firmware, a patch
-- | and a pool of voices, addressed by name. A firmware instance is one module:
-- | it holds one pitch, set by a param that lands at the start of a 128-frame
-- | quantum, so two notes sent to one instance in one quantum would both strike
-- | the second pitch. Each synth is therefore a RACK of modules, one per voice,
-- | and reef's allocator (`Reef.Voices`, the same one the BEAM runs) picks which
-- | module takes a note: round-robin, random, lowest free, and what to steal.
-- | This module only realises the choice.
-- |
-- | ## Params by name
-- |
-- | A patch names its params as geode-web's `firmwares.js` does, including the
-- | ones the hardware panel never had. The modules are loaded through `Named`, a
-- | `Panel` whose param IS its name; the typed panels (`Geode.Obsidian` and the
-- | rest) still supply the names this module sets itself, so a renamed param
-- | fails the build here rather than going quiet.
-- |
-- | ## Notes have ends
-- |
-- | A note is geode-web's held note: `noteOn` at its start, `noteOff` at its
-- | end. On Plaits the gate times velocity holds LEVEL open until the
-- | note-off, then the note dies away at DECAY's rate; on Rings `noteOn`
-- | strums and the note-off does nothing. `silence` sends every module its
-- | note-off now, for a stop or a Hush.
-- |
-- | A note-off ends only the note it names, and once queued it cannot be
-- | withdrawn. So when a module still sounding is struck again at the same
-- | pitch, the new note is nudged by a thousandth of a semitone (a tenth of a
-- | cent): the old note-off no longer matches it, and does not cut it short.
-- |
-- | ## The first note loads
-- |
-- | Loading compiles the wasm and starts a worklet, which takes a moment and
-- | needs the AudioContext a gesture made. The first note asked of a firmware
-- | starts that, and is dropped: a late note is worse than a missing one. Call
-- | `warm` from the gesture that chooses the firmware, so the first played note
-- | already sounds.
-- |
-- | ## The mix
-- |
-- | Every module sounds into its synth's bus, and the buses into this page's
-- | master and limiter (`Triggerfish.Geode.Mix`), whose levels the Dashboard's
-- | mixer sets and whose meters it shows. Each bus also sends to a reverb and a
-- | delay, whose effects (Celestine, Magnetite) load the first time the mix
-- | is applied.
-- |
-- | AudioWorklet runs only on a secure page: https, or http on localhost. On
-- | `http://<host>:3023` from another machine the load fails, and the page
-- | says so in the console once.
module Triggerfish.Geode
  ( module Triggerfish.Geode.Firmware
  , Note
  , play
  , playPart
  , silence
  , silenceSynth
  , warm
  , refresh
  , hostOwned
  , followTempo
  ) where

import Prelude

import Data.Array (elem, find, replicate, (!!))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int (toNumber)
import Data.Int as Int
import Effect.Random (random)
import Triggerfish.Geode.Modulation as Modulation
import Triggerfish.Geode.Panels (Panels)
import Triggerfish.Geode.Panels as GeodePanels
import Data.Number (abs, infinity)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Foldable (traverse_)
import Data.Traversable (for_, traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console as Console
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Geode.Audio (At(..), AudioContext, Distribution(..), Seconds(..), class Panel)
import Geode.Audio as GA
import Geode.Beryl as Beryl
import Geode.Calcite as Calcite
import Geode.Galena as Galena
import Geode.Mica as Mica
import Geode.Obsidian as Obsidian
import Geode.MixedParts as MP
import Geode.ObsidianParts as OP
import Triggerfish.Geode.Parts as Parts
import Triggerfish.Geode.Tween as Tween
import Reef.Voices (Action(..), Voices)
import Reef.Voices as RV
import Triggerfish.Geode.Firmware (Firmware(..), allFirmwares, firmwareFromKey, firmwareKey, firmwareLabel, firmwareModule, firmwareSummary, isKit, isParts, ownsVoices)
import Triggerfish.Geode.Mix (Master)
import Triggerfish.Geode.Mix as Mix
import Triggerfish.Geode.Synth (Synth)
import Triggerfish.Geode.Instruments as Instruments
import Triggerfish.Geode.Synth as Synth
import Type.Proxy (Proxy(..))

-- | One note: MIDI number, velocity (0–127), when (ms from now) and how long.
-- | The same shape as `Vetula.Voice.Note`.
type Note = { note :: Int, velocity :: Int, delayMs :: Number, durMs :: Number }

-- | Where geode-web's `web/` is served, on this page's origin.
distribution :: Distribution
distribution = Distribution "/geode/"

-- | A firmware's panel addressed by name: the param is its name, as
-- | `firmwares.js` lists it.
newtype Named (f :: Symbol) = Named String

instance IsSymbol f => Panel (Named f) where
  firmwareName _ = reflectSymbol (Proxy :: Proxy f)
  paramName (Named name) = name

-- | A loaded module, whatever its firmware: what can be done to it. Pitches
-- | are MIDI notes; velocity is 0 to 1. A note to a part (from 1) goes to
-- | that part on a parts module; any other module ignores the part.
type Module =
  { set :: String -> Number -> At -> Effect Unit
  , noteOn :: Number -> Number -> At -> Effect Unit
  , noteOff :: Number -> At -> Effect Unit
  , noteOnPart :: Int -> Number -> Number -> At -> Effect Unit
  , noteOffPart :: Int -> Number -> At -> Effect Unit
  }

-- | How a firmware is played: the MIDI range its notes are held to, the
-- | params set once at load, and the params a note drives (its pitch, and on
-- | Plaits LEVEL and the patch flags the held note uses). Those are the
-- | host's, not the patch's.
type Realise =
  { lo :: Int
  , hi :: Int
  , setup :: Array (Tuple String Number)
  , driven :: Array String
  }

realise :: Firmware -> Realise
realise = case _ of
  Obsidian -> plaits 24 96
    [ GA.paramName Obsidian.Note, GA.paramName Obsidian.Level, GA.paramName Obsidian.TriggerPatched, GA.paramName Obsidian.LevelPatched ]
  Mica -> plaits 36 72
    [ GA.paramName Mica.Key, GA.paramName Mica.Level, GA.paramName Mica.TriggerPatched, GA.paramName Mica.LevelPatched ]
  -- a Rings note is V/OCT above its tonic: two octaves either side of it
  Galena -> rings (GA.paramName Galena.Note) (GA.paramName Galena.StrumPatched) (GA.paramName Galena.Tonic)
  Calcite -> rings (GA.paramName Calcite.VOct) (GA.paramName Calcite.StrumPatched) (GA.paramName Calcite.Tonic)
  -- a kit's note is which pads it strikes: any MIDI note, set nothing
  ObsidianKit -> { lo: 0, hi: 127, setup: [], driven: [] }
  -- a part's pitch is its note's, and nothing else is the host's
  ObsidianParts -> plaits 24 96 []
  -- a part's pitch is its note's on every engine (a Rings engine's V/OCT
  -- about its own fixed FREQUENCY or tonic)
  MixedParts -> { lo: 0, hi: 127, setup: [], driven: [] }
  -- Rings as it ships: V/OCT above FREQUENCY, the note at V/OCT 0
  Beryl -> rings (GA.paramName Beryl.VOct) (GA.paramName Beryl.StrumPatched) (GA.paramName Beryl.Frequency)
  -- Opal plays any note it is given, and keeps its own envelopes
  Opal -> { lo: 0, hi: 127, setup: [], driven: [] }
  where
  plaits lo hi driven = { lo, hi, setup: [], driven }
  rings pitch strum tonic =
    { lo: ringsTonic - 24, hi: ringsTonic + 24
    , setup: [ Tuple strum 1.0, Tuple tonic (toNumber ringsTonic) ]
    , driven: [ pitch ] }

ringsTonic :: Int
ringsTonic = 60

-- | The params this module plays a firmware with, which a patch must not set:
-- | the rack leaves them out.
hostOwned :: Firmware -> Array String
hostOwned f =
  let r = realise f
  in r.driven <> map (\(Tuple p _) -> p) r.setup

-- | A synth's modules, as they stand.
data Rack
  = Loading
  | Failed
  | Ready (Array Module)

-- | A synth as it sounds: its rack, reef's allocator state, and for each
-- | module (each part, on a parts synth) the pitch of its last note and when
-- | that note's note-off lands (AudioContext seconds).
type Live =
  { synth :: Synth
  , rack :: Rack
  , voices :: Voices
  , lastPitch :: Array Number
  , heldUntil :: Array Number
  -- each module's last note, for its envelopes (Cenote's modulation)
  , strikes :: Array (Maybe Modulation.Strike)
  }

type State =
  { context :: Ref (Maybe AudioContext)
  , master :: Ref (Maybe Master)
  -- the send buses whose Geode effect has been asked for, by key
  , effects :: Ref (Array String)
  -- the tempo the page's clock last said, for the effects that sync to it
  , tempo :: Ref (Maybe Number)
  , synths :: Ref (Maybe (Array Synth))
  , live :: Ref (Map String Live)
  -- the firmwares' params, for the ranges a jack moves a knob across
  , panels :: Ref (Maybe Panels)
  -- whether the modulation's tick runs, and how far ahead each synth's
  -- modulation is scheduled (AudioContext seconds)
  , ticking :: Ref Boolean
  , scheduled :: Ref (Map String Number)
  }

state :: State
state = unsafePerformEffect ado
  context <- Ref.new Nothing
  master <- Ref.new Nothing
  effects <- Ref.new []
  tempo <- Ref.new Nothing
  synths <- Ref.new Nothing
  live <- Ref.new Map.empty
  panels <- Ref.new Nothing
  ticking <- Ref.new false
  scheduled <- Ref.new Map.empty
  in { context, master, effects, tempo, synths, live, panels, ticking, scheduled }

-- | The shared context (48 kHz, as the firmwares' time constants require),
-- | made on first use and resumed if the browser suspended it.
context :: Effect AudioContext
context = do
  existing <- Ref.read state.context
  ctx <- case existing of
    Just c -> pure c
    Nothing -> do
      c <- GA.newAudioContext
      Ref.write (Just c) state.context
      pure c
  launchAff_ (void (attempt (GA.resume ctx)))
  pure ctx

-- | This page's master, made with the first module: set from the stored mix,
-- | reporting its meters, and following the mix as another page changes it.
master :: Effect Master
master = Ref.read state.master >>= case _ of
  Just m -> pure m
  Nothing -> do
    ctx <- context
    m <- Mix.newMaster ctx
    Ref.write (Just m) state.master
    Ref.read state.tempo >>= traverse_ (Mix.setTempo m)
    applyMix
    Mix.startMeters m
    Mix.onChange applyMix
    pure m

-- | Set the master, every sounding synth's bus and sends, and the returns
-- | from the stored mix, and put each return's effect in place.
applyMix :: Effect Unit
applyMix = Ref.read state.master >>= traverse_ \m -> do
  mix <- Mix.load
  Mix.setMasterGain m (Mix.masterGain mix)
  Mix.setLimiter m mix.limiter
  live <- Ref.read state.live
  for_ live \l -> for_ (Parts.buses l.synth) \name -> do
    b <- Mix.bus m name
    Mix.setBusGain m b (Mix.busGain mix { name, voices: l.synth.voices })
    for_ Mix.allSends \send -> Mix.setSendGain m b send (Mix.sendGain mix name send)
  Mix.setDelayToReverb m (Mix.delayToReverbGain mix)
  for_ Mix.allSends \send -> do
    Mix.setReturnGain m send (Mix.returnGain mix send)
    loaded <- Mix.hasEffect m send
    if loaded then Mix.applyEffectParams m send (Mix.returnOf send mix).patch
    else loadEffect m send

-- | The tempo this page's clock runs at (Link's, with the rig up). Call it as
-- | the clock reports; only a change reaches the effects.
followTempo :: Number -> Effect Unit
followTempo bpm = do
  last <- Ref.read state.tempo
  unless (map (\t -> abs (t - bpm) < 0.01) last == Just true) do
    Ref.write (Just bpm) state.tempo
    Ref.read state.master >>= traverse_ \m -> Mix.setTempo m bpm

-- | Load a send bus's effect, once, and put it in place when it comes. Until
-- | then the bus is silent; if it cannot load, it stays so, and says why.
loadEffect :: Master -> Mix.Send -> Effect Unit
loadEffect m send = do
  let key = Mix.sendKey send
  asked <- Ref.read state.effects
  unless (key `elem` asked) do
    Ref.write (Array.snoc asked key) state.effects
    ctx <- context
    launchAff_ do
      result <- attempt case send of
        Mix.Reverb -> attach ctx (Proxy :: Proxy (Named "celestine"))
        Mix.Delay -> attach ctx (Proxy :: Proxy (Named "magnetite"))
      liftEffect case result of
        Left err -> Console.warn ("Geode: could not load " <> Mix.effectLabel send <> "; the " <> key <> " bus is silent: " <> show err)
        Right _ -> applyMix
  where
  attach :: forall f. IsSymbol f => AudioContext -> Proxy (Named f) -> Aff Unit
  attach ctx p = do
    i <- GA.load distribution ctx p
    liftEffect (Mix.attachEffect m send i)

-- | The synths as stored, read once and then kept; another tab's change
-- | arrives through `Synth.onChange`.
synths :: Effect (Array Synth)
synths = Ref.read state.synths >>= case _ of
  Just xs -> pure xs
  Nothing -> do
    xs <- Instruments.load
    Ref.write (Just xs) state.synths
    Synth.onChange refresh
    pure xs

-- | Read the store again and bring every sounding synth into line: a patch
-- | change is applied now, a smaller pool keeps its first modules, and a new
-- | firmware or a larger pool loads afresh. Call after saving the synths.
refresh :: Effect Unit
refresh = do
  xs <- Instruments.load
  Ref.write (Just xs) state.synths
  live <- Ref.read state.live
  for_ (Map.toUnfoldable live :: Array (Tuple String Live)) \(Tuple name l) ->
    case Synth.find name xs of
      Nothing -> retire name l
      Just s
        | s.firmware /= l.synth.firmware -> retire name l
        -- a param taken out of the patch goes back to the firmware's own
        -- value, which only a fresh load knows
        | Array.any (\k -> not (Object.member k (Parts.modulePatch s))) (Object.keys (Parts.modulePatch l.synth)) -> retire name l
        -- so does a jack taken out: its knob goes back to where it is set
        | Array.any (\k -> not (k `elem` Parts.moduleJacks s)) (Parts.moduleJacks l.synth) -> retire name l
        | otherwise -> case l.rack of
            Ready modules
              | Array.length modules < s.voices -> retire name l
              | otherwise -> do
                  for_ modules (applyPatch s)
                  Ref.modify_ (Map.insert name (fresh s l.rack)) state.live
            _ -> retire name l
  applyMix

-- | Take a synth out of play: its gates closed and its rack forgotten, to be
-- | loaded again by the next note.
-- |
-- | The modules are not released, because geode-audio has no way to (asked of
-- | the Mini): they stay connected, silent. A firmware or pool change is rare
-- | enough for that to wait.
retire :: String -> Live -> Effect Unit
retire name l = do
  close l
  Ref.modify_ (Map.delete name) state.live

fresh :: Synth -> Rack -> Live
fresh s rack =
  { synth: s, rack, voices: RV.empty (Synth.instrumentOf s), lastPitch: replicate slots (-1.0), heldUntil: replicate slots 0.0
  , strikes: replicate slots Nothing }
  where
  slots
    | isParts s.firmware = Synth.partCount
    | ownsVoices s.firmware = opalSlots
    | otherwise = s.voices

applyPatch :: Synth -> Module -> Effect Unit
applyPatch s m = for_ (Object.toUnfoldable (Parts.modulePatch s) :: Array (Tuple String Number)) \(Tuple p v) ->
  unless (p `elem` hostOwned s.firmware) (m.set p v Now)

-- | Start loading a synth now, so the first note it is asked for already
-- | sounds.
warm :: String -> Effect Unit
warm name = do
  xs <- synths
  for_ (Synth.find name xs) ensure

-- | Load a synth's rack once. A note asked of it meanwhile is dropped.
ensure :: Synth -> Effect Unit
ensure s = Ref.read state.live >>= \live -> case Map.lookup s.name live of
  Just _ -> pure unit
  Nothing -> do
    Ref.modify_ (Map.insert s.name (fresh s Loading)) state.live
    startModulation
    ctx <- context
    launchAff_ do
      result <- attempt (traverse (\_ -> load ctx s) (replicate s.voices unit))
      liftEffect $ Ref.modify_ (Map.update (\l -> if l.synth.firmware == s.firmware then Just (l { rack = rackOf result }) else Just l) s.name) state.live
      case result of
        Left err -> Console.warn ("Geode: could not load " <> s.name <> " from /geode/ (AudioWorklet needs https or localhost): " <> show err)
        Right _ -> pure unit
  where
  rackOf = case _ of
    Right modules -> Ready modules
    Left _ -> Failed

-- | One module of a synth's firmware, set up and patched, on the speakers.
load :: AudioContext -> Synth -> Aff Module
load ctx s = case s.firmware of
  Obsidian -> named (Proxy :: Proxy (Named "obsidian"))
  Mica -> named (Proxy :: Proxy (Named "mica"))
  Galena -> named (Proxy :: Proxy (Named "galena"))
  Calcite -> named (Proxy :: Proxy (Named "calcite"))
  ObsidianKit -> named (Proxy :: Proxy (Named "obsidian-kit"))
  Opal -> named (Proxy :: Proxy (Named "opal"))
  Beryl -> named (Proxy :: Proxy (Named "beryl"))
  MixedParts -> do
    i <- GA.load distribution ctx (Proxy :: Proxy MP.Param)
    let
      onPart n f = for_ (MP.part n) f
      m = { set: \name v at -> for_ (Map.lookup name mixedParams) \p -> GA.set i p v at
          , noteOn: \pitch v at -> GA.noteOn i pitch (GA.Velocity v) at
          , noteOff: \pitch at -> GA.noteOff i pitch at
          , noteOnPart: \n pitch v at -> onPart n \pt -> MP.noteOnPart i pt pitch (GA.Velocity v) at
          , noteOffPart: \n pitch at -> onPart n \pt -> MP.noteOffPart i pt pitch at }
    ready i m
  ObsidianParts -> do
    i <- GA.load distribution ctx (Proxy :: Proxy OP.Param)
    let
      onPart n f = for_ (OP.part n) f
      m = { set: \name v at -> for_ (partsParam name) \p -> GA.set i p v at
          , noteOn: \pitch v at -> GA.noteOn i pitch (GA.Velocity v) at
          , noteOff: \pitch at -> GA.noteOff i pitch at
          , noteOnPart: \n pitch v at -> onPart n \pt -> OP.noteOnPart i pt pitch (GA.Velocity v) at
          , noteOffPart: \n pitch at -> onPart n \pt -> OP.noteOffPart i pt pitch at }
    ready i m
  where
  named :: forall f. IsSymbol f => Proxy (Named f) -> Aff Module
  named p = do
    i <- GA.load distribution ctx p
    let m = { set: \name v at -> GA.set i (Named name :: Named f) v at
            , noteOn: \pitch v at -> GA.noteOn i pitch (GA.Velocity v) at
            , noteOff: \pitch at -> GA.noteOff i pitch at
            , noteOnPart: \_ pitch v at -> GA.noteOn i pitch (GA.Velocity v) at
            , noteOffPart: \_ pitch at -> GA.noteOff i pitch at }
    ready i m
  ready :: forall p. GA.Instrument p -> Module -> Aff Module
  ready i m = do
    liftEffect do
      for_ (realise s.firmware).setup \(Tuple param v) -> m.set param v Now
      applyPatch s m
    liftEffect do
      mm <- master
      if isParts s.firmware then
        for_ (Array.range 0 (Parts.outputs - 1)) \k -> Mix.bus mm (Parts.busOf s.name k) >>= Mix.connectOutput i k
      else Mix.bus mm s.name >>= Mix.connect i
      applyMix
    pure m

-- | Play one note on a synth, at `delayMs` from now, for `durMs`. An unknown
-- | synth (a route to one since deleted) plays nothing. On a parts synth it
-- | plays part 1.
play :: String -> Note -> Effect Unit
play name = playPart name 1

-- | Play one note on a part of a synth (from 1). A synth without parts plays
-- | it as `play` does.
playPart :: String -> Int -> Note -> Effect Unit
playPart name part n = do
  xs <- synths
  for_ (Synth.find name xs) \s -> Ref.read state.live >>= \live -> case Map.lookup name live of
    Nothing -> ensure s
    Just l -> case l.rack of
      Ready modules
        | isKit s.firmware -> for_ (Array.head modules) \m -> hit m n
        | isParts s.firmware -> for_ (Array.head modules) \m -> strikePart m l (clamp 1 Synth.partCount part) n
        | ownsVoices s.firmware -> for_ (Array.head modules) \m -> hold m l n
        | otherwise -> strike modules l n
      _ -> pure unit

-- | A part's note: no voice is chosen here (the part allocates its own), but
-- | the part keeps its last pitch and note-off as a module does, so a pitch
-- | struck again while sounding is nudged, and its envelopes follow it.
strikePart :: Module -> Live -> Int -> Note -> Effect Unit
strikePart m l part n = do
  ctx <- context
  Seconds now <- GA.currentTime ctx
  let
    i = part - 1
    r = realise l.synth.firmware
    at = now + 0.01 + max 0.0 n.delayMs / 1000.0
    durMs = max 20.0 n.durMs
    end = at + durMs / 1000.0
    base = toNumber (clamp r.lo r.hi n.note)
    sounding = fromMaybe 0.0 (l.heldUntil !! i) > at
    pitch = if sounding && (l.lastPitch !! i) == Just base then base + 0.001 else base
    velocity = toNumber (clamp 0 127 n.velocity) / 127.0
  m.noteOnPart part pitch velocity (At (Seconds at))
  m.noteOffPart part pitch (At (Seconds end))
  draw <- random
  let struck = { at, strike: { velocity: clamp 1 127 n.velocity, gateMs: durMs, random: 2.0 * draw - 1.0 } }
  Ref.modify_ (Map.update (\cur -> Just cur
    { strikes = fromMaybe cur.strikes (Array.updateAt i (Just struck) cur.strikes)
    , lastPitch = fromMaybe cur.lastPitch (Array.updateAt i pitch cur.lastPitch)
    , heldUntil = fromMaybe cur.heldUntil (Array.updateAt i end cur.heldUntil) }) l.synth.name) state.live
  when (Array.any (\p -> Modulation.hasJacks p.mod) l.synth.parts) do
    Ref.modify_ (Map.update (Just <<< min at) l.synth.name) state.scheduled
    tick

-- | How many notes an Opal keeps track of, for the nudge: its voices.
opalSlots :: Int
opalSlots = 24

-- | A note on a firmware that gives notes to its voices itself (Opal): held
-- | from its start to its end, no voice chosen here. A pitch struck again
-- | while it sounds is nudged by a thousandth of a semitone for each copy
-- | sounding, so an earlier note-off does not end it; the slots remember the
-- | last notes, the oldest overwritten.
hold :: Module -> Live -> Note -> Effect Unit
hold m l n = do
  ctx <- context
  Seconds now <- GA.currentTime ctx
  let
    r = realise l.synth.firmware
    at = now + 0.01 + max 0.0 n.delayMs / 1000.0
    durMs = max 20.0 n.durMs
    end = at + durMs / 1000.0
    base = toNumber (clamp r.lo r.hi n.note)
    copies = Array.length (Array.filter identity (Array.zipWith (\p u -> u > at && p >= base && p < base + 0.5) l.lastPitch l.heldUntil))
    pitch = base + 0.001 * toNumber copies
    velocity = toNumber (clamp 0 127 n.velocity) / 127.0
    -- the slot ending first: free, or the oldest
    slot = fromMaybe 0 (Array.findIndex (_ == Array.foldl min infinity l.heldUntil) l.heldUntil)
  m.noteOn pitch velocity (At (Seconds at))
  m.noteOff pitch (At (Seconds end))
  draw <- random
  let struck = { at, strike: { velocity: clamp 1 127 n.velocity, gateMs: durMs, random: 2.0 * draw - 1.0 } }
  Ref.modify_ (Map.update (\cur -> Just cur
    { strikes = fromMaybe cur.strikes (Array.updateAt 0 (Just struck) cur.strikes)
    , lastPitch = fromMaybe cur.lastPitch (Array.updateAt slot pitch cur.lastPitch)
    , heldUntil = fromMaybe cur.heldUntil (Array.updateAt slot end cur.heldUntil) }) l.synth.name) state.live
  when (Modulation.hasJacks l.synth.mod) do
    Ref.modify_ (Map.update (Just <<< min at) l.synth.name) state.scheduled
    tick

-- | A kit's note: its pads with that key struck, at the note's time. No
-- | voice is chosen and no note-off sent (the kit ignores them), and the
-- | note is never nudged, since a pad matches its key exactly.
hit :: Module -> Note -> Effect Unit
hit m n = do
  ctx <- context
  Seconds now <- GA.currentTime ctx
  let at = now + 0.01 + max 0.0 n.delayMs / 1000.0
  m.noteOn (toNumber (clamp 0 127 n.note)) (toNumber (clamp 0 127 n.velocity) / 127.0) (At (Seconds at))

-- | Ask reef which voice takes the note, then hold it on that module from
-- | its start to its end. Reef's clock is this context's, in ms.
strike :: Array Module -> Live -> Note -> Effect Unit
strike modules l n = do
  ctx <- context
  Seconds now <- GA.currentTime ctx
  let
    at = now + 0.01 + max 0.0 n.delayMs / 1000.0
    durMs = max 20.0 n.durMs
    end = at + durMs / 1000.0
    expired = (RV.expireAt (at * 1000.0) l.voices).voices
    chosen = RV.noteOn (at * 1000.0) n.note durMs expired
    voice = find (const true) (Array.mapMaybe (voiceOf <<< _.action) chosen.emits)
  Ref.modify_ (Map.update (\cur -> Just cur { voices = chosen.voices }) l.synth.name) state.live
  for_ voice \i -> for_ (modules !! i) \m -> do
    let
      r = realise l.synth.firmware
      base = toNumber (clamp r.lo r.hi n.note)
      sounding = fromMaybe 0.0 (l.heldUntil !! i) > at
      -- the same pitch on a module still sounding: nudged, so the queued
      -- note-off of the note before does not end this one
      pitch = if sounding && (l.lastPitch !! i) == Just base then base + 0.001 else base
      velocity = toNumber (clamp 0 127 n.velocity) / 127.0
      when' t = At (Seconds t)
    m.noteOn pitch velocity (when' at)
    m.noteOff pitch (when' end)
    draw <- random
    let struck = { at, strike: { velocity: clamp 1 127 n.velocity, gateMs: durMs, random: 2.0 * draw - 1.0 } }
    Ref.modify_ (Map.update (\cur -> Just cur { strikes = fromMaybe cur.strikes (Array.updateAt i (Just struck) cur.strikes) }) l.synth.name) state.live
    -- the schedule already reaches past the note's start, played as if no
    -- note were coming: take it back to the start and schedule again now
    when (Modulation.hasJacks l.synth.mod) do
      Ref.modify_ (Map.update (Just <<< min at) l.synth.name) state.scheduled
      tick
    Ref.modify_ (Map.update (\cur -> Just cur
      { lastPitch = fromMaybe cur.lastPitch (Array.updateAt i pitch cur.lastPitch)
      , heldUntil = fromMaybe cur.heldUntil (Array.updateAt i end cur.heldUntil) }) l.synth.name) state.live
  where
  voiceOf = case _ of
    Gate i true -> Just i
    Trigger i _ -> Just i
    _ -> Nothing

-- ---------------------------------------------------------------------------
-- Modulation (Cenote): LFOs and envelopes moving the knobs they are jacked to
-- ---------------------------------------------------------------------------

-- | How often the tick runs, how far ahead it schedules, and the step
-- | between scheduled values. Control rate, not audio rate (AC, 2026-12-12:
-- | the modular rig is for that).
tickMs :: Int
tickMs = 25

horizon :: Number
horizon = 0.08

step :: Number
step = 0.01

-- | Start the tick, once a page, and load the firmwares' params for the
-- | ranges jacks move across.
startModulation :: Effect Unit
startModulation = do
  running <- Ref.read state.ticking
  unless running do
    Ref.write true state.ticking
    launchAff_ do
      result <- attempt GeodePanels.load
      liftEffect case result of
        Right ps -> Ref.write (Just ps) state.panels
        Left _ -> pure unit
    everyImpl tickMs tick

-- | Schedule every jacked knob of every sounding synth from where its
-- | schedule reached to the horizon.
tick :: Effect Unit
tick = Ref.read state.context >>= traverse_ \ctx -> do
  Seconds now <- GA.currentTime ctx
  bpm <- fromMaybe 120.0 <$> Ref.read state.tempo
  panels <- fromMaybe Object.empty <$> Ref.read state.panels
  live <- Ref.read state.live
  sched <- Ref.read state.scheduled
  for_ (Map.toUnfoldable live :: Array (Tuple String Live)) \(Tuple name l) ->
    case l.rack of
      Ready modules | isParts l.synth.firmware, Array.any (\p -> Modulation.hasJacks p.mod) l.synth.parts -> do
        let
          from = max (now + step) (fromMaybe 0.0 (Map.lookup name sched))
          n = Int.floor ((now + horizon - from) / step)
          times = map (\k -> from + toNumber k * step) (Array.range 0 (n - 1))
        when (n > 0) do
          Ref.modify_ (Map.insert name (from + toNumber n * step)) state.scheduled
          for_ (Array.head modules) \m -> for_ (Array.mapWithIndex Tuple l.synth.parts) \(Tuple i part) ->
            when (Modulation.hasJacks part.mod) $ for_ times \t ->
              let
                sound = { specs: GeodePanels.paramsOf part.engine panels, allowed: (_ `elem` Parts.soundParamsOf part.engine), patch: part.patch, tween: part.tween, mod: part.mod }
                srcAt src = Modulation.sourceAt part.mod { bpm, voice: 0, strike: join (l.strikes !! i) } t src
              in for_ (soundAt sound srcAt) \(Tuple p v) -> m.set (Parts.moduleName l.synth.firmware part.engine (i + 1) p) v (At (Seconds t))
      Ready modules | Modulation.hasJacks l.synth.mod -> do
        let
          from = max (now + step) (fromMaybe 0.0 (Map.lookup name sched))
          n = Int.floor ((now + horizon - from) / step)
          times = map (\k -> from + toNumber k * step) (Array.range 0 (n - 1))
          owned = hostOwned l.synth.firmware
          sound = { specs: GeodePanels.paramsOf l.synth.firmware panels, allowed: \p -> not (p `elem` owned), patch: l.synth.patch, tween: l.synth.tween, mod: l.synth.mod }
        when (n > 0) do
          Ref.modify_ (Map.insert name (from + toNumber n * step)) state.scheduled
          for_ (Array.mapWithIndex Tuple modules) \(Tuple i m) -> for_ times \t ->
            let srcAt src = Modulation.sourceAt l.synth.mod { bpm, voice: i, strike: join (l.strikes !! i) } t src
            in for_ (soundAt sound srcAt) \(Tuple p v) -> m.set p v (At (Seconds t))
      _ -> pure unit

-- | A sound's moving knobs at one instant, given each source's value then:
-- | every jacked knob at its jack, and, when a jack moves its `tween`, the
-- | tween itself and every knob that differs between the sound and the one
-- | it tweens to, at their in-between (`Geode.Tween`). A jacked knob that
-- | also tweens moves about its in-between value.
soundAt
  :: { specs :: Array GeodePanels.ParamSpec, allowed :: String -> Boolean, patch :: Object.Object Number
     , tween :: Maybe Tween.TweenTo, mod :: Modulation.Modulation }
  -> (Modulation.Source -> Number)
  -> Array (Tuple String Number)
soundAt s srcAt = Array.mapMaybe valueOf params
  where
  specOf p = find (\sp -> sp.name == p) s.specs
  jackOf p = Object.lookup p s.mod.jacks
  rangeOf sp base = { lo: sp.min, hi: sp.max, base }
  at sp base = case jackOf sp.name of
    Just j -> Modulation.jackValue (rangeOf sp base) j (srcAt j.source)
    Nothing -> base
  t0 = fromMaybe 0.0 (Object.lookup "tween" s.patch)
  tw = maybe t0 (\sp -> at sp t0) (specOf "tween")
  blended = maybe Object.empty (\to -> Tween.blend tw s.patch to.patch) s.tween
  tweening = case s.tween of
    Just to | Object.member "tween" s.mod.jacks -> Tween.moving s.patch to
    _ -> []
  params = Array.nub (Array.filter s.allowed (Object.keys s.mod.jacks) <> tweening)
  baseOf sp = case Object.lookup sp.name blended of
    Just v -> v
    Nothing -> fromMaybe (if sp.name `elem` Tween.continuous then Tween.knobDefault sp.name else (sp.min + sp.max) / 2.0) (Object.lookup sp.name s.patch)
  valueOf p = specOf p <#> \sp -> Tuple p (if p == "tween" then tw else at sp (baseOf sp))

foreign import everyImpl :: Int -> Effect Unit -> Effect Unit

-- | Every module's note-off now: what a transport's stop or a Hush asks. A
-- | Plaits dies away at DECAY's rate; a Rings rings out on its own.
silence :: Effect Unit
silence = do
  live <- Ref.read state.live
  for_ live close
  Ref.write (map (\l -> l { voices = (RV.allOff 0.0 l.voices).voices, heldUntil = map (const 0.0) l.heldUntil }) live) state.live

-- | One synth's note-off now, the others left playing.
silenceSynth :: String -> Effect Unit
silenceSynth name = do
  live <- Ref.read state.live
  for_ (Map.lookup name live) \l -> do
    close l
    Ref.write (Map.insert name (l { voices = (RV.allOff 0.0 l.voices).voices, heldUntil = map (const 0.0) l.heldUntil }) live) state.live

close :: Live -> Effect Unit
close l = case l.rack of
  Ready modules
    | isParts l.synth.firmware -> for_ (Array.head modules) \m ->
        for_ (Array.mapWithIndex Tuple l.lastPitch) \(Tuple i p) -> m.noteOffPart (i + 1) p Now
    -- one module keeping many notes (Opal): every note it was given
    | ownsVoices l.synth.firmware -> for_ (Array.head modules) \m -> for_ l.lastPitch \p -> m.noteOff p Now
    | otherwise -> for_ (Array.zip modules l.lastPitch) \(Tuple m p) -> m.noteOff p Now
  _ -> pure unit

-- | A parts module's param by its name (`part3.timbre`, `gain`), as
-- | geode-audio types it; a name it does not have is nothing.
partsParam :: String -> Maybe OP.Param
partsParam name = Map.lookup name partsParams

-- | A `mixed-parts` module's params by name (`part3.opal_release`, `gain`).
mixedParams :: Map String MP.Param
mixedParams = Map.fromFoldable (map (\p -> Tuple (GA.paramName p) p) (Array.cons MP.Gain perPart))
  where
  perPart = do
    n <- Array.range 1 Synth.partCount
    pt <- Array.fromFoldable (MP.part n)
    pp <- [ MP.Engine, MP.Level, MP.Pan, MP.Out
          , MP.ObsidianBank, MP.ObsidianSlot, MP.ObsidianHarmonics, MP.ObsidianTimbre, MP.ObsidianMorph, MP.ObsidianDecay, MP.ObsidianFold, MP.ObsidianDetune, MP.ObsidianVoices, MP.ObsidianBankB, MP.ObsidianSlotB, MP.ObsidianTween
          , MP.BerylStructure, MP.BerylBrightness, MP.BerylDamping, MP.BerylPosition, MP.BerylResonator, MP.BerylPolyphony
          , MP.OpalRegistration, MP.OpalAttack, MP.OpalDecay, MP.OpalSustain, MP.OpalRelease, MP.OpalVelocity, MP.OpalDetune, MP.OpalWidth, MP.OpalTone, MP.OpalFx, MP.OpalFxAmount
          , MP.CalciteTuning, MP.CalciteChord, MP.CalciteBrightness, MP.CalciteDamping, MP.CalcitePosition, MP.CalciteTonic, MP.CalciteTemper, MP.CalciteResonator, MP.CalcitePitchMode, MP.CalciteTintinnabuli ]
    pure (MP.PartParam pt pp)

partsParams :: Map String OP.Param
partsParams = Map.fromFoldable (map (\p -> Tuple (GA.paramName p) p) (Array.cons OP.Gain perPart))
  where
  perPart = do
    n <- Array.range 1 Synth.partCount
    pt <- Array.fromFoldable (OP.part n)
    pp <- [ OP.Bank, OP.Slot, OP.Harmonics, OP.Timbre, OP.Morph, OP.Decay, OP.Fold, OP.Detune, OP.Level, OP.Pan, OP.Voices, OP.Out ]
    pure (OP.PartParam pt pp)
