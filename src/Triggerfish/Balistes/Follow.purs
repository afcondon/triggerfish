-- | Triggerfish.Balistes.Follow — what the rig says as it plays a
-- | `balistes $ "<a b>"` line, so the page can show the beat that is playing.
-- |
-- | The rig's Balistes voice announces each event of the line ahead of the
-- | step it begins on (`reef_balistes_voice`):
-- |
-- |   balistes-now <step> <word>           a rhythm, from that step
-- |   balistes-now <step> ~                a rest
-- |
-- | A fill line (`balistes $ fill "<f!7 t>"`) is announced as its value
-- | changes, ahead of the step, the same way:
-- |
-- |   balistes-fill-at <step> 1|0          the pattern fills from that step, or not
-- |   balistes-fill-at <step> -            no pattern: FILL is the page's F alone
-- |
-- | Evaluating the line is announced too (`played balistes line <pattern>`,
-- | which the shell's transport hears), and a hush or a stop ends it.
module Triggerfish.Balistes.Follow
  ( Now
  , parseNow
  , FillAt
  , parseFillAt
  , endsLine
  ) where

import Prelude

import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), indexOf, splitAt, stripPrefix)

-- | From sixteenth `step`, the line plays `word` ("~" for a rest).
type Now = { step :: Int, word :: String }

-- | A word is one token: anything after it (a Grids engine state, from a rig
-- | older than 2026-12-18) is not read, and the word plays as it names.
parseNow :: String -> Maybe Now
parseNow msg = do
  rest <- stripPrefix (Pattern "balistes-now ") msg
  { before: stepText, after: afterStep } <- cut rest
  step <- Int.fromString stepText
  pure { step, word: maybe afterStep _.before (cut afterStep) }
  where
  cut s = indexOf (Pattern " ") s <#> \i ->
    let parts = splitAt i s in { before: parts.before, after: (splitAt 1 parts.after).after }

-- | Whether a frame from the rig ends the line: the rig hushed, all of it or
-- | Balistes, or a page stopped the Balistes voice.
endsLine :: String -> Boolean
endsLine msg = msg == "hushed" || msg == "hushed balistes" || msg == "stopped balistes"

-- | From sixteenth `step`, the rig's fill pattern fills (`Just true`), does
-- | not (`Just false`), or there is no pattern (`Nothing`).
type FillAt = { step :: Int, on :: Maybe Boolean }

parseFillAt :: String -> Maybe FillAt
parseFillAt msg = do
  rest <- stripPrefix (Pattern "balistes-fill-at ") msg
  i <- indexOf (Pattern " ") rest
  let parts = splitAt i rest
  step <- Int.fromString parts.before
  on <- case (splitAt 1 parts.after).after of
    "1" -> Just (Just true)
    "0" -> Just (Just false)
    "-" -> Just Nothing
    _ -> Nothing
  pure { step, on }
