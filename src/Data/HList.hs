-----------------------------------------------------------------------------
-- |
-- Module      :  Data.HList
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Hierarchically organised text.
--
-- The `HList` type is a header string with a list of subsidiaries,
-- each of which is itself an `HList`.  It is used to build output
-- pages, where each atomic object is rendered as a header line and
-- composite objects as lists of rendered constituent objects.
--
-- The 'fromHList' function flattens an `HList` to a list of lines,
-- and 'indentList' renders the tree as a hierarchical bullet list.
--
-----------------------------------------------------------------------------
module Data.HList ( HList(..)
                  , toHList
                  , hlist
                  , maybeHList
                  , jhlist
                  , appendToHList
                  , isEmptyHList
                  , fromHList
                  , indentList
       ) where

-- | A header line with a list of subsidiaries.
data HList = HList String [ HList ]
   deriving ( Eq, Show )

-- | Wrap a single string as a childless 'HList'.
hlist :: String -> HList
hlist s = HList s []

-- | Make a Maybe 'HList' from a string.
-- Nothing is returned for an empty string.
maybeHList :: String -> Maybe HList
maybeHList "" = Nothing
maybeHList s = Just $ HList s []

-- | Make a Just 'HList' from a string, whether or not it is empty.
jhlist :: String -> Maybe HList
jhlist = Just . hlist

-- | Append children at the end of the subsidiary list.
appendToHList :: [ HList ] -> HList -> HList
appendToHList ys (HList s xs) = HList s (xs ++ ys)

-- | Is the `HList` empty?
-- It is considered empty if both the header string and the
-- list of subsidiaries are empty.
isEmptyHList :: HList -> Bool
isEmptyHList (HList "" []) = True
isEmptyHList _ = False

-- | Convert a list of strings to an 'HList'.
-- Empty strings are dropped; the first remaining string becomes
-- the header and the rest its subsidiaries.
toHList :: [ String ] -> HList
toHList [] = HList "" []
toHList ("":xs) = toHList xs
toHList (x:xs) = HList x $ map hlist xs

-- | Flatten an 'HList' to a list of lines: the header line followed
-- by the lines of the subsidiaries in order.
--
-- An empty header in a subsidiary is kept as a blank line, so that
-- empty children can be used for spacing, but the entirely empty
-- 'HList' gives no lines.
fromHList :: HList -> [ String ]
fromHList (HList "" []) = []
fromHList (HList x ys) = x : concatMap fromHList' ys

-- | Flatten a subsidiary.  Unlike 'fromHList', an empty header gives
-- a blank line rather than nothing.
fromHList' :: HList -> [ String ]
fromHList' (HList x ys) = x : concatMap fromHList' ys

-- | Render an 'HList' as a hierarchical markdown list: every header
-- gets a bullet, and subsidiaries are indented one level further.
indentList :: HList -> HList
indentList = indentList' "+ "

indentList' :: String -> HList -> HList
indentList' s (HList x ys) = HList (s ++ x) $ map (indentList' ("    " ++ s)) ys
