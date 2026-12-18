-- | Triggerfish.Balistes.Stage — the stage's copy of Balistes's named
-- | beats, which `balistes $ "<a b>"` on the rig plays by name
-- | (`balistes/rhythm/<word>`, the word the name's slug). A rhythm's text
-- | is its printed form, its name as typed. Internal, as Vetula's
-- | progressions are: the user sees beats and words, never this copy.
module Triggerfish.Balistes.Stage
  ( stagePrefix
  , bankRhythms
  , rhythmDrag
  , dragPrefix
  , rhythmHint
  ) where

import Prelude

import Data.Array (concatMap)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Reef.Balistes.Lepidoptera (printPattern)
import Triggerfish.Balistes.TriSnapshot (parseTri, retiredGrids, rhythmOfContent)
import Triggerfish.Preset (Preset, wordsOf)

-- | Where the stage keeps Balistes's beats (`Triggerfish.StageCopy`).
stagePrefix :: String
stagePrefix = "balistes/rhythm/"

-- | The bank's named rhythms as the stage keeps them, by every word each
-- | plays by. Captures (no name) are not, nor retired Grids beats.
bankRhythms :: Array Preset -> Map String String
bankRhythms presets = Map.fromFoldable (concatMap one presets)
  where
  one p = fromMaybe [] do
    name <- p.name
    text <- printPattern <$> rhythmOfContent name p.content
    pure (map (\word -> Tuple word text) (wordsOf p))

-- | What a drag of a bank row carries: `balistes-beat <word>` for a named
-- | beat (Limulus places the word), "" for anything else.
rhythmDrag :: Preset -> String
rhythmDrag p = case p.name, p.word of
  Just _, Just word | Just _ <- parseTri p.content -> dragPrefix <> word
  _, _ -> ""

-- | What hovering a row says.
rhythmHint :: Preset -> String
rhythmHint p
  | retiredGrids p.content = "A Grids beat. Grids was removed from Balistes (December 2026), so this keeps what was saved but cannot play it. Delete it when you no longer want it."
  | rhythmDrag p == "" = "Click: recall it. Double-click: name it (named, it can be dragged into Limulus)."
  | otherwise = "Click: recall it. Double-click: rename it. Drag it into Limulus, where it plays as " <> fromMaybe "" p.word <> ": onto a balistes line it joins the alternation; anywhere else it starts a new line."

dragPrefix :: String
dragPrefix = "balistes-beat "
