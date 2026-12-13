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
          bullet
         , narrativeH
         , commentH
         , storyObjectH
         , paragraphsH
         , dlMaybeH
         , indexH
         , hheader
       ) where

import Data.HList
import ArM.Story
import ArM.Helper
import Data.Maybe

-- | Prefix a string to make it a bullet in a markdown list.
bullet :: String -> String
bullet s = "+ " ++ s

-- | Render the narrative, one 'HList' entry per paragraph, so that
-- each paragraph becomes one bullet or one line.  The narrative is
-- set in italics, which is what tells it apart from the comment.
narrativeH :: StoryObject a => a -> [ HList ]
narrativeH = map hlist . map italic . filter (not . null) . narrative

-- | Render the comment, one 'HList' entry per paragraph, so that
-- each paragraph becomes one bullet or one line.  The comment is
-- set in roman type, which is what tells it apart from the
-- narrative.
commentH :: StoryObject a => a -> [ HList ]
commentH = map hlist . filter (not . null) . comment

-- | Render a story object as an 'HList':  the header line built by
-- the given function, followed by the free text of the object.
-- The caller supplies the header:  a trait heads its entry with
-- the full stat line, a story entry with its name.
storyObjectH :: StoryObject a => ( a -> String ) -> a -> HList
storyObjectH f ob = HList ( f ob ) $ narrativeH ob ++ commentH ob

paragraphsH :: [ String ] -> HList
paragraphsH = HList "" . map (\x -> HList "" [ hlist x ] )

-- | Render a description list item
dlMaybeH :: String -> Maybe String -> HList
dlMaybeH x y = HList x [ hlist (':':' ':fromMaybe "---" y), hlist "" ]

-- | Write a bullet list of links to the pages of a list of saga
-- objects, under the given header.
indexH :: HarmObject h => String -> [ h ] -> HList
indexH h = indentList . HList h . map ( hlist . pagesLink . stateName )

-- | Render a header as a Hlist
hheader :: String -> Maybe HList
hheader h = Just $ HList "" [ hlist h ]
