-- | **What the routing grid has folded**, kept in this browser: a machine's
-- | rows (`row:balistes`) or a group of columns (`col:Modular`), each `true`
-- | when folded. Only a choice made is kept; a group never chosen folds by
-- | whether it holds a route (`Triggerfish.Routing.Matrix`).
module Triggerfish.Routing.Folds
  ( Folds
  , load
  , save
  ) where

import Prelude

import Data.Either (either)
import Data.Maybe (maybe)
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Simple.JSON (readJSON, writeJSON)
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage (getItem, setItem)

type Folds = Object Boolean

storageKey :: String
storageKey = "triggerfish.routing.folds"

load :: Effect Folds
load = do
  stored <- getItem storageKey =<< localStorage =<< window
  pure (maybe Object.empty (either (const Object.empty) identity <<< readJSON) stored)

save :: Folds -> Effect Unit
save folds = setItem storageKey (writeJSON folds) =<< localStorage =<< window
