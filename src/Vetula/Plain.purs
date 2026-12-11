-- | **A card played in the browser, without Tidal.**
-- |
-- | Triggerfish must not link Littorina, Tidal's engine, which is GPL
-- | (docs/kb/plans/gpl-boundary-review.md, step 4). Every Tidal evaluation of
-- | a card happens on the rig (Architeuthis, `Tidal.Vetula.Card`), and the
-- | browser plays a card the plain way: this module. It is our own small model
-- | of time, written for Vetula, not a port of anything.
-- |
-- | A `Plain` answers "which strikes overlap cycle c?". A strike is a chord (or
-- | one note of an arp) over an interval of cycles. The scheduler strikes the
-- | ones whose onset falls in the cycle it is asked about, so a chord held over
-- | several cycles by `slow` sounds once.
-- |
-- | What plays here: a card's chords one per cycle, a captured phrase as it was
-- | recorded, slow and fast, arp up/down/updown at a rate, strum, and the
-- | pitch verbs (transpose, octave, voice, select) and velocity with a literal
-- | argument. What plays only on the rig: a mini-notation argument (it reads as
-- | its literal value here, and so usually as the verb's default), the index
-- | figure arp (`arp "0 1 2"`) and the text-hatch sequence.
module Vetula.Plain
  ( Strike
  , Plain
  , chords
  , phrase
  , mapNotes
  , slow
  , fast
  , arp
  , gate
  , onsetsIn
  , soundingAt
  , cycleRand
  ) where

import Prelude

import Data.Array (concatMap, filter, find, index, length, mapMaybe, nub, nubByEq, range)
import Data.Int (round, toNumber)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number (floor, sin)
import Data.Tuple (Tuple(..))

-- | A chord (or a single arp note) sounding from `start` to `stop`, in cycles.
type Strike = { start :: Number, stop :: Number, notes :: Array Int }

-- | The strikes overlapping cycle `c`, as absolute intervals.
newtype Plain = Plain (Int -> Array Strike)

overlapping :: Int -> Array Strike -> Array Strike
overlapping c = filter \s -> s.start < toNumber (c + 1) && s.stop > toNumber c

-- | A sequence of chords, one per cycle, looping. Empty: silence.
chords :: Array (Array Int) -> Plain
chords cs = Plain \c ->
  let n = length cs
  in if n == 0 then []
     else case index cs (((c `mod` n) + n) `mod` n) of
       Just ns -> [ { start: toNumber c, stop: toNumber (c + 1), notes: ns } ]
       Nothing -> []

-- | A captured phrase over `bars` cycles: each note's onset (micros, within a
-- | clip `len` long) is put on a grid of `ppq` steps per cycle, notes on one step
-- | make a chord, and each chord is held to the next onset. Loops every `bars`.
phrase :: Int -> Number -> Int -> Array { fireUnixMicros :: Number, pitch :: Int } -> Plain
phrase ppq len bars evs =
  let steps = ppq * bars
      stepOf e = clamp 0 (steps - 1) (round (e.fireUnixMicros / max 1.0 len * toNumber steps))
      grouped = Map.toUnfoldable (Map.fromFoldableWith (flip (<>)) (map (\e -> Tuple (stepOf e) [ e.pitch ]) evs)) :: Array (Tuple Int (Array Int))
      at i = case index grouped i of
        Just (Tuple s ps) ->
          let next = case index grouped (i + 1) of
                Just (Tuple s2 _) -> s2
                Nothing -> steps
          in Just { start: toNumber s / toNumber ppq, stop: toNumber next / toNumber ppq, notes: nub ps }
        Nothing -> Nothing
      one = mapMaybe at (range 0 (length grouped - 1))
  in Plain \c ->
       let loop = ((c `mod` bars) + bars) `mod` bars
           base = toNumber (c - loop)
       in overlapping c (map (\s -> s { start = s.start + base, stop = s.stop + base }) one)

-- | Change every strike's notes.
mapNotes :: (Array Int -> Array Int) -> Plain -> Plain
mapNotes f (Plain p) = Plain \c -> map (\s -> s { notes = f s.notes }) (p c)

scale :: Number -> Strike -> Strike
scale k s = s { start = s.start * k, stop = s.stop * k }

-- | Stretch over `n` cycles.
slow :: Int -> Plain -> Plain
slow n0 (Plain p) = Plain \c ->
  let n = max 1 n0
      inner = Int.floor (toNumber c / toNumber n)
  in overlapping c (map (scale (toNumber n)) (p inner))

-- | Squeeze `n` cycles into one.
fast :: Int -> Plain -> Plain
fast n0 (Plain p) = Plain \c ->
  let n = max 1 n0
  -- a strike longer than an inner cycle is answered by each cycle it overlaps
  in overlapping c (nubByEq sameStrike (concatMap (\k -> map (scale (1.0 / toNumber n)) (p k)) (range (c * n) (c * n + n - 1))))
  where
  sameStrike a b = a.start == b.start && a.stop == b.stop && a.notes == b.notes

-- | Arpeggiate: each strike becomes `rate` steps per cycle of its own length,
-- | walking its notes (already in the order wanted) and cycling them.
arp :: Int -> Plain -> Plain
arp rate (Plain p) = Plain \c -> overlapping c (concatMap burst (p c))
  where
  burst s =
    let m = length s.notes
        d = s.stop - s.start
        n = max 1 (round (d * toNumber rate))
        sd = d / toNumber n
    in if m == 0 then []
       else mapMaybe
              (\j -> (\note -> { start: s.start + toNumber j * sd, stop: s.start + toNumber (j + 1) * sd, notes: [ note ] })
                       <$> index s.notes (j `mod` m))
              (range 0 (n - 1))

-- | Use `f p` on the cycles `holds` picks, and `p` on the rest.
gate :: (Int -> Boolean) -> (Plain -> Plain) -> Plain -> Plain
gate holds f p@(Plain plain) =
  let Plain changed = f p
  in Plain \c -> if holds c then changed c else plain c

-- | The strikes that BEGIN in cycle `c`: what the scheduler sounds then.
onsetsIn :: Int -> Plain -> Array Strike
onsetsIn c (Plain p) = filter (\s -> s.start >= toNumber c && s.start < toNumber (c + 1)) (p c)

-- | The notes sounding at time `t` (in cycles), if any.
soundingAt :: Number -> Plain -> Maybe (Array Int)
soundingAt t (Plain p) =
  _.notes <$> find (\s -> s.start <= t && t < s.stop) (p (Int.floor t))

-- | A deterministic value in [0,1) for a cycle (a hashed sine), for `prob`:
-- | the same cycle always gives the same answer.
cycleRand :: Int -> Number
cycleRand c =
  let v = sin (toNumber c * 12.9898 + 78.233) * 43758.5453
  in v - floor v
