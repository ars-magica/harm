-- |
-- Module      :  ArM.IO.Read
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Functions to read and process ArM files.
--
-- This module is an internal module used by `ArM.IO`.
--
-- This module is an internal module used by `ArM.IO`.
module ArM.IO.Read (
          readSagaFile
         , loadSaga
       ) where

import Data.Aeson (FromJSON)
import Data.Aeson.Generic (readObject)
import Data.List ( nub )
import qualified Data.Map as M

import ArM.Story
import ArM.Saga
import ArM.Types.Harm
import ArM.Trait
import ArM.Types.Advancement
-- import ArM.Story
import ArM.DB
import ArM.Helper

import ArM.Debug.Trace

-- * Read Saga Files
-- 
-- | Read a saga from JSON.  Return Maybe SagaFile.
readSagaFile :: String -- ^ Filename
             -> IO (Maybe SagaFile)
readSagaFile = readObject

-- | Load constituent objects for a saga.
loadSaga :: SagaFile -> IO Saga
loadSaga saga = do
   db <- readDBs "spell" (const "") $ spellFiles saga
   wdb <- readDBs "name" (const "") $ weaponFiles saga
   adb <- readDBs "name" (const "") $ armourFiles saga
   bdb <- readDBs "bookID" bookKeySource $ bookFiles saga
   cs <- mapM readArM $ characterFiles saga
   cov <- mapM readArM ( covenantFiles saga )
   let covs = filterNothing cov
       catalog = registerBooks bdb covs
   warnUnresolvedRefs catalog covs
   return $ trace "Saga" $ Saga
           { sagaFile = saga
           , seasonTime = GameStart
           , covenants = toDB $ map (resolveBookRefs catalog) covs
           , characters = toDB $ filterNothing cs
           , imagePath = imageDir saga
           , spells = db
           , weaponsDB = wdb
           , armourDB = adb
           , books = catalog
           }

-- ** The central book database

-- | All the possessions held by a covenant, in its current state as
-- well as in all its advancement records.
allCovPossessions :: Covenant -> [ Possession ]
allCovPossessions cov = possessions cov
     ++ concatMap covAdvPossessions
              (covenantDesign cov ++ futureCovAdvancement cov)
     ++ concatMap (covAdvPossessions . explicitAdv)
              (pastCovAdvancement cov ++ covenantPregame cov)

-- | The possessions acquired and lost in one advancement record.
covAdvPossessions :: CovAdvancement -> [ Possession ]
covAdvPossessions ad = acquired ad ++ lost ad

-- | Register all books held by the covenants in the central book
-- database.  Books already present in the database take precedence.
registerBooks :: BookDB -> [ Covenant ] -> BookDB
registerBooks db covs = M.union db $ M.fromList
      [ (bookID b, b) | p <- concatMap allCovPossessions covs
                      , b <- bookTexts p ]

-- | Resolve the book references in all of a covenant's possessions
-- against the central book database.
resolveBookRefs :: BookDB -> Covenant -> Covenant
resolveBookRefs db cov = cov
     { possessions = map (resolveBookRef db) (possessions cov)
     , covenantDesign = map (resolveCovAdv db) (covenantDesign cov)
     , futureCovAdvancement = map (resolveCovAdv db) (futureCovAdvancement cov)
     , pastCovAdvancement = map (resolveAug db) (pastCovAdvancement cov)
     , covenantPregame = map (resolveAug db) (covenantPregame cov)
     }
  where
    resolveAug db' a = a { explicitAdv = resolveCovAdv db' (explicitAdv a)
                         , inferredAdv = resolveCovAdv db' (inferredAdv a) }
    resolveCovAdv db' ad = ad
           { acquired = map (resolveBookRef db') (acquired ad)
           , lost = map (resolveBookRef db') (lost ad)
           }

-- | Print a warning for every book reference that the catalogue
-- cannot resolve, once per book ID.
warnUnresolvedRefs :: BookDB    -- ^ the catalogue
                   -> [ Covenant ]
                   -> IO ()
warnUnresolvedRefs db covs = mapM_ warn $ nub
      [ k | p <- concatMap allCovPossessions covs
          , Just k <- [ bookRef p ]
          , not (M.member k db) ]
  where
    warn k = putStrLn ("WARNING [loadSaga] no book with ID "
                        ++ k ++ " in the database")


-- ** Read Character and Covenant Data

-- | The `ReadArM` class wraps loading of an object, loading of constituent
-- files, and pregame advancement into one operaion.
class (Advance t, FromJSON t) => ReadArM t  where
    -- | Load constituent files, such as book database files for Covenants.
    loadArM :: Maybe t -> IO (Maybe t)
    loadArM = return

    -- | Read a character from JSON.  Return Maybe Character
    readArM :: String -- ^ Filename
            -> IO (Maybe t)
    readArM fn = readObject fn >>= loadArM >>= return . prepMaybe 
          where prepMaybe Nothing = Nothing
                prepMaybe (Just x) = Just $ prepare x

instance ReadArM Character
instance ReadArM Covenant where
    loadArM Nothing  =  return Nothing
    loadArM (Just cov) = loadCov1 cov >>= loadCov2 >>= return . Just


loadCov1 :: Covenant -> IO (Covenant)
loadCov1 cov = mapM loadCovAdvancement (futureCovAdvancement cov)
         >>= return . ( \x -> cov { futureCovAdvancement = x } )
loadCov2 :: Covenant -> IO (Covenant)
loadCov2 cov = mapM loadCovAdvancement (covenantDesign cov)
         >>= return . ( \x -> cov { covenantDesign = x } )

loadCovAdvancement :: CovAdvancement -> IO (CovAdvancement)
loadCovAdvancement ad = loadCovAdvancement' (bookFile ad) ad

loadCovAdvancement' :: Maybe String -> CovAdvancement -> IO (CovAdvancement)
loadCovAdvancement' Nothing ad = return ad
loadCovAdvancement' (Just fn) ad = readBookFile fn
      >>= return . ( \ r -> ad { acquired = acquired ad ++ r } ) . wrapBooks

