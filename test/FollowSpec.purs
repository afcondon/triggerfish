-- | **What the rig says as it plays Balistes** (`Triggerfish.Balistes.Follow`):
-- | the fill line's announcements, read exactly, and anything else ignored;
-- | and what a Grids beat banked before Grids was removed (2026-12-18) does now.
module Test.FollowSpec (runFollowTests) where

import Prelude

import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.String (Pattern(..), contains)
import Effect (Effect)
import Effect.Console (log)
import Reef.Balistes.Pattern (emptyPattern)
import Test.Assert (assert')
import Triggerfish.Balistes.Follow (parseFillAt, parseNow)
import Triggerfish.Balistes.Stage (bankRhythms, rhythmDrag, rhythmHint)
import Triggerfish.Balistes.TriSnapshot (parseTri, retiredGrids, rhythmContent)
import Triggerfish.Preset (newPreset, withWords)

check :: String -> Boolean -> Effect Unit
check name ok = do
  assert' ("follow: " <> name) ok
  log ("  ✓ " <> name)

runFollowTests :: Effect Unit
runFollowTests = do
  log "Balistes follow: the fill line"
  check "fills from a step" (parseFillAt "balistes-fill-at 112 1" == Just { step: 112, on: Just true })
  check "stops filling" (parseFillAt "balistes-fill-at 128 0" == Just { step: 128, on: Just false })
  check "no pattern: FILL is the page's own" (parseFillAt "balistes-fill-at 130 -" == Just { step: 130, on: Nothing })
  check "anything else is not a fill frame"
    (parseFillAt "balistes-fill-at 130 maybe" == Nothing && parseFillAt "balistes-now 12 groove" == Nothing && parseFillAt "balistes-fill 1" == Nothing)
  log "Balistes follow: the line's beats"
  check "a rhythm from a step" (parseNow "balistes-now 64 groove" == Just { step: 64, word: "groove" })
  check "a rest" (parseNow "balistes-now 80 ~" == Just { step: 80, word: "~" })
  check "an older rig's Grids engine state after the word is not read"
    (parseNow "balistes-now 96 shuffle {\"x\":128,\"y\":128}" == Just { step: 96, word: "shuffle" })
  log "Balistes: a Grids beat kept from before Grids was removed"
  let grids = "M\n128 128 192 150 170 0 70 | 0 0 0 0"
      bank = withWords [ newPreset grids (Just "shuffle"), newPreset (rhythmContent (emptyPattern "" 16)) (Just "groove") ]
  check "is recognised, and does not parse" (retiredGrids grids && isNothing (parseTri grids))
  check "a rhythm is not mistaken for one" (not (retiredGrids (rhythmContent (emptyPattern "" 16))))
  check "is not put on the stage, so the rig plays its word as a rest"
    (Map.member "groove" (bankRhythms bank) && not (Map.member "shuffle" (bankRhythms bank)))
  check "cannot be dragged into Limulus, and its hint says why"
    (case bank of
      [ g, _ ] -> rhythmDrag g == "" && contains (Pattern "Grids was removed") (rhythmHint g)
      _ -> false)
