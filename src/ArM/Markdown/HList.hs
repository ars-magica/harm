{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Markdown.HList
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Auxiliary functions to render data as 'HList' objects.
--
-- These are helpers used by the 'HOutput' instances in
-- "ArM.Markdown.HOutput".
--
-----------------------------------------------------------------------------
module ArM.Markdown.HList (
          effectMP
         , bullet
         , narrativeH
         , commentH
         , paragraphsH
         , dlMaybeH
         , characterIndexH
         , covenantIndexH
         , hheader
       ) where

import Data.HList
import ArM.Types.Harm
import ArM.Story
import ArM.Helper
import Data.Maybe

-- | Prefix a string to make it a bullet in a markdown list.
bullet :: String -> String
bullet s = "+ " ++ s

-- | Render comment and narrative
effectMP :: String -> [String] -> Maybe HList 
effectMP _ [] = Nothing
effectMP _ [x] = Just $ HList x []
effectMP h xs = Just $ HList h $ map ( \ s -> HList s [] ) xs

-- | Render the narrative comment.
narrativeH :: StoryObject a => a -> Maybe HList
narrativeH = effectMP "Background" . map italic . narrative

-- | Render the comment.
commentH :: StoryObject a => a -> Maybe HList
commentH = effectMP "Comment" . comment

paragraphsH :: [ String ] -> HList
paragraphsH = HList "" . map (\x -> HList "" [ hlist x ] )

-- | Render a description list item
dlMaybeH :: String -> Maybe String -> HList
dlMaybeH x y = HList x [ hlist (':':' ':fromMaybe "---" y), hlist "" ]

-- | Write a bullet list of links for a list of characters
characterIndexH :: [Character] -> HList
characterIndexH = indentList . HList "Characters" . map (hlist . pagesLink . stateName)
-- | Write a bullet list of links for a list of characters
covenantIndexH :: [Covenant] -> HList
covenantIndexH = indentList . HList "Covenants" . map (hlist . pagesLink . stateName)

-- | Render a header as a Hlist
hheader :: String -> Maybe HList
hheader h = Just $ HList "" [ hlist h ]
