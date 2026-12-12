{-# LANGUAGE DeriveGeneric #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Types.Harm
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
-- 
-- Description :  Stateful objects that can be looked up in a Saga
--
-- This module is kept separate from "ArM.Types.HarmObject" because it
-- declares instances for many types which import on HarmObject.
--
-----------------------------------------------------------------------------
module ArM.Types.Harm ( HarmSagaObject(..)
                      -- * Character
                      , Character(..)
                      , CharacterConcept(..)
                      , CharacterType(..)
                      , fullConceptName
                      -- * Covenant
                      , Covenant(..)
                      , CovenantConcept(..)
                      , findCov
                      -- * Saga
                      , Saga(..)
                      , SagaFile(..)
                      , MystConfig(..)
                      , rootDir
                      , stateSeasons
                      , advSeasons
                      ) where

import ArM.Trait
import ArM.Types.Harm.Saga
import ArM.Story
import ArM.Types.Harm.Covenant
import ArM.Types.Harm.Character
import ArM.Helper

import qualified Data.Map as M

-- | It is possibly to search for a 'HarmObject' by 'HarmKey' throughout
-- a 'Saga' object.  The 'HarmSagaObject' class enables this.
--
-- The queries of "ArM.Saga.Context" are built on `harmLookup`, and
-- `toDB` is used by the loader to build the saga maps.
class KeyObject h => HarmSagaObject h where
   -- | Get an object by key from a `SagaState` object
   harmGet :: Saga -> HarmKey -> Maybe h
   harmGet s k = harmLookup k s
   -- | Look up an object in a SagaState
   harmLookup :: HarmKey -> Saga -> Maybe h
   -- | Turn a list of objects into a Map
   toDB :: [h] -> M.Map String h
   toDB = M.fromList . toPairs
   -- | Map objects to (key,object) pairs.
   toPairs :: [h] -> [(String,h)]
   toPairs = filterNothing . map toPair 
   -- | Map an object to (key,object) pair.
   -- This extracts the String ID from the `HarmKey` object, and keys of
   -- the wrong type give Nothing.
   toPair :: h -> Maybe (String,h)

instance HarmSagaObject Covenant where
   harmLookup (CovenantKey k) = M.lookup k . covenants
   harmLookup _ = \ _ -> Nothing
   toPair = f . g
      where f (CovenantKey k,ob) = Just (k,ob)
            f _ = Nothing
            g ob = (harmKey ob,ob)
instance HarmSagaObject Character where
   harmLookup (CharacterKey k) = M.lookup k . characters
   harmLookup _ = \ _ -> Nothing
   toPair = f . g
      where f (CharacterKey k,ob) = Just (k,ob)
            f _ = Nothing
            g ob = (harmKey ob,ob)
instance HarmSagaObject Lab where
   harmLookup k saga = g $ M.mapMaybe ( harmFind k . labs ) ( covenants saga )
      where g = mhead . M.elems
   toPair = f . g
      where f (LabKey k,ob) = Just (k,ob)
            f _ = Nothing
            g ob = (harmKey ob,ob)
