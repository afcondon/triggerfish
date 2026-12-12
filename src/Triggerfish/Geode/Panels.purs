-- | **Each firmware's params, as geode-web describes them**: read at run time
-- | from `/geode/firmwares.js`, the same table geode-web's own demo page draws,
-- | so a param the Mini adds is offered here without a change on this side.
-- |
-- | Every param is listed, the ones the hardware panel never had (`panel:
-- | false`) included: in software there is no limit of jacks (AC, 2026-12-11).
module Triggerfish.Geode.Panels
  ( ParamSpec
  , Kind(..)
  , Panels
  , load
  , paramsOf
  , paramsNamed
  ) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Aff (Aff)
import Foreign.Object (Object)
import Foreign.Object as Object
import Triggerfish.Geode.Firmware (Firmware, firmwareKey)

data Kind = Knob | Choice | Toggle

derive instance Eq Kind

type ParamSpec =
  { name :: String
  , label :: String
  , kind :: Kind
  , min :: Number
  , max :: Number
  , step :: Number
  , options :: Array String
  -- on the hardware's panel, as opposed to reachable only in software
  , panel :: Boolean
  }

-- | Every firmware's params, by firmware key.
type Panels = Object (Array ParamSpec)

type Raw =
  { name :: String, label :: String, kind :: String, min :: Number, max :: Number
  , step :: Number, options :: Array String, panel :: Boolean }

-- | The table, from this origin's `/geode/`. Fails where geode-web is not
-- | served (the web build); the caller shows no params then.
load :: Aff Panels
load = map (map (map spec)) (toAffE loadImpl)
  where
  spec (r :: Raw) = r { kind = kindOf r.kind }
  kindOf = case _ of
    "choice" -> Choice
    "toggle" -> Toggle
    _ -> Knob

paramsOf :: Firmware -> Panels -> Array ParamSpec
paramsOf f ps = fromMaybe [] (Object.lookup (firmwareKey f) ps)

-- | A firmware's params by its name in `firmwares.js`: the effects', which
-- | are not synth firmwares.
paramsNamed :: String -> Panels -> Array ParamSpec
paramsNamed name ps = fromMaybe [] (Object.lookup name ps)

foreign import loadImpl :: Effect (Promise (Object (Array Raw)))
