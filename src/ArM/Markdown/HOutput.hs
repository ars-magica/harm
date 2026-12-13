-- The HOutput instance for Saga is a deliberate orphan: the class
-- lives in ArM.Markdown.Output and the type in ArM.Types.Harm, and
-- this module is where the rendering of the saga belongs.
{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Markdown.HOutput
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  The 'HOutput' knot for rendering sagas.
--
-- This module ties the 'HOutput' instances together and renders the
-- saga itself: the front page, the state pages, and the validation
-- messages of the saga.  The class is defined in "ArM.Markdown.Output"
-- and re-exported here; the instances are imported from the domain
-- modules:
--
-- + traits and possessions -- "ArM.Markdown.Traits"
-- + advancements -- "ArM.Markdown.Advancements"
-- + characters -- "ArM.Markdown.Character"
-- + covenants -- "ArM.Markdown.Covenant"
-- + libraries -- "ArM.Markdown.Library"
--
-----------------------------------------------------------------------------
module ArM.Markdown.HOutput (
          module ArM.Markdown.Output
         , sagaStateH
       ) where

import Data.HList
import ArM.Markdown.Output
import ArM.Markdown.Traits            ()  -- instances
import ArM.Markdown.Advancements     ()  -- instances
import ArM.Markdown.Character        ()  -- instances
import ArM.Markdown.Covenant         ()  -- instances
import ArM.Markdown.Library          ()  -- instances
import ArM.Markdown.HList
import ArM.Markdown.Saga
import ArM.Types.Harm
import ArM.Types.Advancement
import ArM.Story
import ArM.Saga
import ArM.Helper

-- * The Saga

instance HOutput Saga where
   printH saga = Just $ HList ( "# " ++ name saga ) ( hs1:hs2:(ts1 ++ ts2) )
      where hs1 = paragraphsH $ map italic $ narrative saga
            hs2 = paragraphsH $ comment saga
            ts1 = [ hlist $ lnk x | x <- reverse $ advSeasons saga ]
            ts2 = [ hlist $ lnk GameStart
                  , hlist $ bullet "[](0001_Annals)"
                  ]
            lnk x = bullet $ "[](" ++ (showKey x) ++ "/index)"

-- * The Saga State

-- | Render the state page for the Saga
sagaStateH :: Saga -> HList
sagaStateH saga = HList ( "# " ++ name saga ++ " - " ++ show (gameSeason saga) )
        [ hlist ""
        , indexH "Characters" $ characterList saga
        , indexH "Covenants" $ covenantList saga
        , HList "" [ hlist "## Advancement Errors" ]
        , errorsH saga
        , HList "" [ hlist  "## Advancement Warnings"  ]
        , warningsH  saga
        ]

-- * Errors

-- | Render the validation errors from a saga
errorsH :: Saga -> HList
errorsH = validationMessagesH isValError
    where isValError (ValidationError _) = True
          isValError _ = False

-- | Render the validation messages of a saga that satisfy the
-- predicate, grouped by character and season.
validationMessagesH :: (Validation -> Bool) -> Saga -> HList
validationMessagesH f saga | null msgs = hlist "No messages"
                           | otherwise = HList "" msgs
    where formatOutput (_,_,_,[]) = Nothing
          formatOutput (cid,_,ssn,vs) = Just $ indentList $
              HList ( show cid ++ ": " ++ ssn )
                    $ (filterNothing $ map printH  vs)
          allMessages = errorList saga
          msgs = filterNothing $ map ( formatOutput . g ) allMessages
          g (x,y,z,vs) = (x,y,z,filter f vs)

-- | Render the validation warnings from a saga
warningsH :: Saga -> HList
warningsH = validationMessagesH isValWarning
    where isValWarning (ValidationWarning _) = True
          isValWarning _ = False
