-- | `Triggerfish.Routing.Store` — localStorage persistence for the unified
-- | routing table.
-- |
-- | Routing is a PREFERENCE: the user's decision about where a machine's output
-- | goes, which nothing on the backend can contradict. So it persists, unlike
-- | anything that asserts what is currently playing (see
-- | `Triggerfish.Transport.Store` for the full form of that rule).
-- |
-- | The encoding is tagged strings rather than the `Destination` sum written
-- | directly. localStorage is a WIRE — an envelope written by an older or newer
-- | build must degrade to "no stored routing, use the defaults" rather than
-- | decode into a destination that means something else. A `DFh2Gate` misread as
-- | a `DEs9Gate` would silently send drums to the wrong module.
-- |
-- | Replaces: `Triggerfish.Odonus.RouteStore` (which held only the envelope
-- | pips), and the shell's ad-hoc `routing` map.
module Triggerfish.Routing.Store
  ( save
  , load
  , heal
  , onChange
  ) where

import Prelude

import Triggerfish.Geode.Firmware (firmwareFromKey, firmwareKey)

import Data.Array (drop, mapMaybe, take, unsnoc)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.String (Pattern(..), split, joinWith)
import Data.String as Str
import Effect (Effect)

import Triggerfish.Routing.Model (Destination(..), InstrumentId(..), Leg, fh2VoiceChannel, Route, Source(..), Table, healPorts, newLeg, sourceKey)

-- | The on-disk shape. Sources and destinations are flat strings so that a row
-- | this build doesn't understand can be dropped individually, rather than
-- | poisoning the whole table.
-- | `fallsBack` is absent from tables saved before 2026-12-11, and reads as
-- | true: every source fell back then.
type Saved = { routes :: Array { source :: String, legs :: Array StoredLeg, fallsBack :: Nullable Boolean } }

-- | `note` is absent from a leg saved before legs carried one (2026-10-13):
-- | it takes the default a new leg would (`RM.newLeg`), so a drum lane's MIDI
-- | leg plays its Drum Rack pad.
type StoredLeg = { dest :: String, offsetMs :: Number, on :: Boolean, note :: Nullable Int }

storeKey :: String
storeKey = "triggerfish.routing.v1"

foreign import _save :: String -> String -> Effect Unit
foreign import _load :: forall a. String -> Effect (Nullable a)
foreign import _stringify :: forall a. a -> String
foreign import _onChange :: String -> Effect Unit -> Effect Unit

-- | Run `callback` whenever ANOTHER tab of this origin saves the table, so two
-- | pages with routers (Triggerfish, Balistes on its own) never hold different
-- | tables, and neither saves a stale one over the other's edit.
onChange :: Effect Unit -> Effect Unit
onChange = _onChange storeKey

-- ---------------------------------------------------------------------------
-- Source codec — mirrors `Model.sourceKey`, which is the canonical spelling
-- ---------------------------------------------------------------------------

sourceOf :: String -> Maybe Source
sourceOf s = case split (Pattern ".") s of
  [ "odonus", "head", n ] -> SOdonusHead <$> Int.fromString n
  [ "drums", "lane", n ] -> SDrumLane <$> Int.fromString n
  -- A Vetula voice name may itself contain dots, so rejoin the tail rather than
  -- requiring exactly three segments.
  _ -> case Str.stripPrefix (Pattern "vetula.voice.") s of
    Just nm -> Just (SVetulaVoice nm)
    Nothing -> map SSeleneBank (Str.stripPrefix (Pattern "selene.bank.") s)

-- The WRITE side is `Model.sourceKey` — this module only decodes. Restating the
-- spelling here would be a second copy to drift, which is precisely how the
-- envelope round-trip broke earlier today.

-- ---------------------------------------------------------------------------
-- Destination codec
-- ---------------------------------------------------------------------------

-- | `kind:field|field`. Ints are re-validated on the way in rather than trusted:
-- | an out-of-range envelope slot or jack would address hardware that isn't
-- | there, and a note going somewhere unintended is worse than a dropped leg.
destStr :: Destination -> String
destStr = case _ of
  DMidi d -> "midi:" <> d.port <> "|" <> show d.channel
  DFh2Env d -> "fh2env:" <> show d.slot
  DFh2Gate d -> "fh2gate:" <> show d.note <> "|" <> show d.jack
  DEs9Gate d -> "es9gate:" <> show d.block <> "|" <> show d.jack
  DEs9Cv d -> "es9cv:" <> show d.jack <> "|" <> show d.gate
  DFh2Voice d -> "fh2voice:ch" <> show d.channel
  -- Only the instrument's NAME is stored. Which jacks it occupies is a fact
  -- about how the rack is patched, not about this preference, and baking the
  -- buses in here would let a saved route go on claiming jacks the module no
  -- longer uses. `Routing.Model.polyJacks` is the one place that knows.
  DPoly d -> "poly:" <> instKey d.inst <> "|" <> (if d.sortByPitch then "1" else "0")
  DContinuo d -> "continuo:" <> show d.channel
  -- Port LAST, because a port name may itself contain "|" (the reason `midi`
  -- has to rejoin); with every fixed field ahead of it the tail is the port
  -- whatever it contains.
  DRample d ->
    "rample:" <> joinWith "|"
      [ show d.channel, show d.voice, show d.trigger, show d.slots
      , show d.pitchOfSlot0, show d.settleMs, d.port
      ]
  -- The set name last, like a port: every fixed field first.
  DSample d ->
    "sample:" <> joinWith "|"
      [ show d.n, show d.begin, show d.end, if d.reverse then "1" else "0"
      , show d.gain, show d.chop, d.set
      ]
  -- The firmware by its geode-web name.
  DGeode d -> "geode:" <> firmwareKey d.firmware
  -- Same rule: every fixed field first, the port as the tail.
  DRamplePoly d ->
    "ramplepoly:" <> joinWith "|"
      ( [ show d.channel, show d.slots, show d.pitchOfSlot0 ]
          <> map show (take 4 (d.triggers <> [ 60, 61, 62, 63 ]))
          <> [ d.port ]
      )

instKey :: InstrumentId -> String
instKey = case _ of
  Saich -> "saich"
  Rings -> "rings"

instOf :: String -> Maybe InstrumentId
instOf = case _ of
  "saich" -> Just Saich
  "rings" -> Just Rings
  _ -> Nothing

destOf :: String -> Maybe Destination
destOf s = case Str.indexOf (Pattern ":") s of
  Nothing -> Nothing
  Just i ->
    let kind = Str.take i s
        rest = Str.drop (i + 1) s
        parts = split (Pattern "|") rest
    in case kind, parts of
      "midi", [ p, c ] -> (\ch -> DMidi { port: p, channel: ch }) <$> inRange 1 16 c
      -- A port name containing "|" would split wrong; rejoin all but the last.
      "midi", _ -> case unsnocStr parts of
        Just { init, last } -> (\ch -> DMidi { port: joinWith "|" init, channel: ch }) <$> inRange 1 16 last
        Nothing -> Nothing
      "fh2env", [ n ] -> (\slot -> DFh2Env { slot }) <$> inRange 1 8 n
      "fh2gate", [ n, j ] -> (\note jack -> DFh2Gate { note, jack }) <$> inRange 0 127 n <*> inRange 1 8 j
      "es9gate", [ b, j ] -> (\block jack -> DEs9Gate { block, jack }) <$> inRange 0 7 b <*> inRange 1 8 j
      -- by channel (`fh2voice:ch12`); stored before 2026-10-19 by its pitch
      -- jack (`fh2voice:3`), which read as that jack's channel
      "fh2voice", [ j ] -> case Str.stripPrefix (Str.Pattern "ch") j of
        Just c -> (\channel -> DFh2Voice { channel }) <$> inRange 1 16 c
        Nothing -> (\jack -> DFh2Voice { channel: fh2VoiceChannel jack }) <$> (inRange 1 7 j >>= \x -> if x `mod` 2 == 1 then Just x else Nothing)
      "es9cv", [ j, g ] -> (\jack gate -> DEs9Cv { jack, gate }) <$> inRange 1 8 j <*> inRange 0 8 g
      -- The one-part form predates the sort flag; read it as unsorted rather
      -- than dropping the leg, so an older saved routing still plays.
      "poly", [ n ] -> (\inst -> DPoly { inst, sortByPitch: false }) <$> instOf n
      "poly", [ n, f ] -> (\inst -> DPoly { inst, sortByPitch: f == "1" }) <$> instOf n
      "continuo", [ c ] -> (\channel -> DContinuo { channel }) <$> inRange 1 16 c
      "geode", [ f ] -> (\firmware -> DGeode { firmware }) <$> firmwareFromKey f
      "rample", _ -> case take 6 parts of
        [ c, v, t, sl, p0, st ] ->
          case joinWith "|" (drop 6 parts) of
            "" -> Nothing
            port ->
              (\channel voice trigger slots pitchOfSlot0 settleMs ->
                  DRample { port, channel, voice, trigger, slots, pitchOfSlot0, settleMs })
                <$> inRange 1 16 c
                <*> inRange 1 4 v
                <*> inRange 0 127 t
                <*> inRange 1 128 sl
                <*> inRange 0 127 p0
                <*> inRange 0 500 st
        _ -> Nothing
      "ramplepoly", _ -> case take 7 parts of
        [ c, sl, p0, t1, t2, t3, t4 ] ->
          case joinWith "|" (drop 7 parts) of
            "" -> Nothing
            port ->
              (\channel slots pitchOfSlot0 a b c' d' ->
                  DRamplePoly { port, channel, slots, pitchOfSlot0, triggers: [ a, b, c', d' ] })
                <$> inRange 1 16 c
                <*> inRange 1 128 sl
                <*> inRange 0 127 p0
                <*> inRange 0 127 t1
                <*> inRange 0 127 t2
                <*> inRange 0 127 t3
                <*> inRange 0 127 t4
        _ -> Nothing
      "sample", _ -> case take 6 parts of
        [ n, b, e, r, g, c ] ->
          case joinWith "|" (drop 6 parts) of
            "" -> Nothing
            set ->
              (\n' begin end reverse gain chop -> DSample { set, n: n', begin, end, reverse: reverse /= 0, gain, chop })
                <$> inRange 0 999 n
                <*> inRange 0 99 b
                <*> inRange 1 100 e
                <*> inRange 0 1 r
                <*> inRange 0 200 g
                <*> inRange 1 16 c
        _ -> Nothing
      _, _ -> Nothing
  where
  inRange lo hi t = case Int.fromString t of
    Just n | n >= lo && n <= hi -> Just n
    _ -> Nothing
  unsnocStr = unsnoc

-- ---------------------------------------------------------------------------

save :: Table -> Effect Unit
save tbl = _save storeKey (_stringify env)
  where
  env :: Saved
  env = { routes: map row tbl }
  row r = { source: sourceKey r.source, legs: map leg r.legs, fallsBack: toNullable (Just r.fallsBack) }
  leg l = { dest: destStr l.dest, offsetMs: l.offsetMs, on: l.on, note: toNullable (Just l.note) }

-- | Move legs off an IAC bus that is gone (`RM.healPorts`), given the ports
-- | there are, and save: the healed table, or `Nothing` when nothing moved.
heal :: Array String -> Effect (Maybe Table)
heal ports = load >>= case _ of
  Just t | healPorts ports t /= t -> do
    let healed = healPorts ports t
    save healed
    pure (Just healed)
  _ -> pure Nothing

-- | Load the stored table, or `Nothing` if absent / unparseable. Individual rows
-- | and legs that fail to decode are DROPPED rather than failing the load: a
-- | destination kind this build doesn't know is a leg that can't be honoured, and
-- | losing it is better than losing every other route with it.
load :: Effect (Maybe Table)
load = do
  ms <- map toMaybe (_load storeKey)
  pure case ms of
    Nothing -> Nothing
    Just (s :: Saved) -> Just (mapMaybe row s.routes)
  where
  row r = case sourceOf r.source of
    Nothing -> Nothing
    Just src -> Just ({ source: src, legs: mapMaybe (leg src) r.legs, fallsBack: fromMaybe true (toMaybe r.fallsBack) } :: Route)
  leg :: Source -> StoredLeg -> Maybe Leg
  leg src l = case destOf l.dest of
    Nothing -> Nothing
    Just d -> Just { dest: d, offsetMs: l.offsetMs, on: l.on, note: fromMaybe (newLeg src d).note (toMaybe l.note) }
