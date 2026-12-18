-- | `Triggerfish.Balistes.TriSnapshot` — a banked Balistes beat as text: the
-- | whole rhythm (a `FixedPattern`, self-contained, not a `library !! i`
-- | index, so it survives library reordering), so it can be pushed to the rig
-- | verbatim. See `docs/DESIGN-tri-snapshot.md`.
-- |
-- | It was named for the three brains Balistes once had (Grids, Rytm and a
-- | Tidal rack); only the rhythm is left. Grids was removed 2026-12-18 (its
-- | engine was a port of Mutable Instruments' GPL firmware). A Grids beat kept
-- | before then is still recognised (`retiredGrids`), so the bank can say what
-- | it is, but it does not parse and does not play.
module Triggerfish.Balistes.TriSnapshot
  ( TriSnapshot(..)
  , printTri
  , parseTri
  , retiredGrids
  , rhythmContent
  , rhythmOfContent
  ) where

import Prelude

import Data.Array (uncons)
import Data.Maybe (Maybe(..))
import Data.String.Common (joinWith, split, trim)
import Data.String.Pattern (Pattern(..))
import Triggerfish.Balistes.Lepidoptera (parsePattern, printPattern)
import Reef.Balistes.Pattern (FixedPattern)

-- | A banked beat: a whole RYTM rhythm.
data TriSnapshot = TSFixed FixedPattern

derive instance eqTriSnapshot :: Eq TriSnapshot

-- ---------------------------------------------------------------------------
-- Text codec — the transferable, localStorage-friendly form.
--
-- A snapshot serialises as `<tag-line>\n<payload>`: a one-char tag, then the
-- rhythm as TEXT — the Lepidoptera "save the rendering, not bespoke structure"
-- rule (`printPattern`, so a slot drops straight into a Tidal line). Parse is
-- total + lenient (`Nothing` on malformed input), mirroring `parsePattern`.
-- ---------------------------------------------------------------------------

-- | **The tags are FROZEN and do not match the names.** `G` is a RYTM rhythm:
-- | it dates from when the rhythms were displayed as "GRIDS". It is the
-- | on-disk discriminator for every beat already in localStorage and in
-- | Amphora; renaming it would silently fail to parse every stored slot.
-- | `M` was a Grids control point (X/Y, densities, randomness, open, push),
-- | retired 2026-12-18 with the Grids engine; `T` was the TIDAL rack
-- | (POLYTRIG), removed 2026-10-02. Neither parses any more.
printTri :: TriSnapshot -> String
printTri (TSFixed p) = "G\n" <> printPattern p

parseTri :: String -> Maybe TriSnapshot
parseTri text = case uncons (split (Pattern "\n") text) of
  Just { head, tail } | trim head == "G" -> TSFixed <$> parsePattern (joinWith "\n" tail)
  _ -> Nothing

-- | Is this stored text a Grids beat, kept before Grids was removed? The bank
-- | keeps such an entry as it was (deleting what someone saved is theirs to
-- | do), and says what it is rather than showing it as nothing at all.
retiredGrids :: String -> Boolean
retiredGrids text = case uncons (split (Pattern "\n") text) of
  Just { head } -> trim head == "M"
  Nothing -> false

-- ---------------------------------------------------------------------------
-- The rhythm name seam
-- ---------------------------------------------------------------------------
--
-- A rhythm's canonical text embeds its name (`balistesPattern "lo house 110" 32`),
-- but the BANK carries names in its envelope. Storing both would give one rhythm
-- two names that drift on rename, so bank content is NAME-STRIPPED and the name is
-- injected back whenever a pattern is handed out — to the editor, to Amphora, to
-- Calypso. The envelope name is the single source of truth.
--
-- Two consequences, both wanted: the glyph fingerprints the SOUND (renaming no
-- longer changes the content hash, so "identical state => identical glyph" is at
-- last true for rhythms as the bank always claimed), and there is one rename path
-- for every beat.
--
-- Verified against all 14 published rhythms: parse -> strip -> print -> parse ->
-- re-inject reproduces the original text byte-for-byte.

-- | A rhythm's bank content: the `TSFixed` wire tag plus its name-stripped text.
-- | NB the tag is the frozen `G`, which means RYTM (see printTri).
rhythmContent :: FixedPattern -> String
rhythmContent p = "G\n" <> printPattern (p { name = "" })

-- | Recover a rhythm from bank content with `name` injected from the envelope.
-- | `Nothing` when the content belongs to another brain or does not parse. Uses
-- | the same tag-line-then-payload split as `parseTri`, so the two agree.
rhythmOfContent :: String -> String -> Maybe FixedPattern
rhythmOfContent name content = case uncons (split (Pattern "\n") content) of
  Just { head, tail } | trim head == "G" ->
    (\p -> p { name = name }) <$> parsePattern (joinWith "\n" tail)
  _ -> Nothing
