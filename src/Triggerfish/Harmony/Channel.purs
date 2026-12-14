-- | **Vetula's harmony, between pages in one browser** (AC, 2026-12-14:
-- | "quantising Odonus from Vetula ... in the browser-only/solo version").
-- |
-- | On the rig, Odonus follows Vetula through the harmony routes, which the
-- | rig resolves (`Reef.Route.resolve`) and publishes as `odonus/feeds`.
-- | Without the rig there is no one to resolve them, so web Vetula says what
-- | it stands in on a `BroadcastChannel`, and web Odonus (and Melichthys)
-- | follows it if asked to. What crosses is plain values, never a pattern:
-- | evaluating Tidal is the rig's (Triggerfish links no Littorina), so a
-- | Vetula card's pattern is not followed here, only the chord sounding.
-- |
-- | - `key`: Vetula's key, as `Reef.Route.printKey` writes it;
-- | - `chord`: the notes of the chord sounding now, or last heard; `[]` none.
-- |
-- | A channel joins pages on one origin only: the Solo machines have to be
-- | served from one site for it to work.
module Triggerfish.Harmony.Channel
  ( Heard
  , Follow(..)
  , followKey
  , followFromKey
  , post
  , listen
  , ask
  , loadFollow
  , saveFollow
  ) where

import Prelude

import Data.Array (find)
import Data.Maybe (Maybe, fromMaybe)
import Effect (Effect)

type Heard = { key :: String, chord :: Array Int }

-- | What a page takes from Vetula: nothing, its key (the grid's scale), or
-- | its key and the chord sounding (the output snaps to the chord).
data Follow = FollowOff | FollowKey | FollowChord

derive instance Eq Follow

followKey :: Follow -> String
followKey = case _ of
  FollowOff -> "off"
  FollowKey -> "key"
  FollowChord -> "chord"

followFromKey :: String -> Maybe Follow
followFromKey k = find (\f -> followKey f == k) [ FollowOff, FollowKey, FollowChord ]

-- | Say what Vetula stands in; a repeat of the last is not sent. A page that
-- | asks is answered with the last, from here.
foreign import post :: Heard -> Effect Unit

-- | Hear Vetula.
foreign import listen :: (Heard -> Effect Unit) -> Effect Unit

-- | Ask a Vetula already open to say it again.
foreign import ask :: Effect Unit

foreign import loadFollowImpl :: String -> Effect String
foreign import saveFollowImpl :: String -> String -> Effect Unit

-- | A page's choice, kept per page (`odonus`, `melichthys`).
loadFollow :: String -> Effect Follow
loadFollow page = loadFollowImpl page <#> \k -> fromMaybe FollowOff (followFromKey k)

saveFollow :: String -> Follow -> Effect Unit
saveFollow page f = saveFollowImpl page (followKey f)
