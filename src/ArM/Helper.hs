-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Helper
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
-- 
-- Description :  Generic and simple helper functions
--
-- The functions in this module have nothing to do with Ars magica.
--
-----------------------------------------------------------------------------
module ArM.Helper (
          trim
         , (//)
         , (-=)
         , showstat
         , maybeList
         , passMaybe
         , maybeShow
         , showBonus
         , showSigned
         , countRepetitions
         , filterNothing
         , uniqueSort
         , pagesLink
         , commaList
         , mtail
         , mhead
         , italic
         , objectOmittingNull
         , objectOmitting
         , pairIf
       ) where

import Data.Aeson ( ToJSON(..), Value(Null, Object), (.=) )
import Data.Aeson.Key ( fromString )
import Data.Aeson.Types ( Pair )
import Data.Aeson.KeyMap ( filter, fromList )
import Data.Maybe ( catMaybes, fromMaybe )
import Data.List ( intercalate, sort )
import qualified Network.URI.Encode as URI
import Data.Char
import Prelude hiding ( filter )

-- |
-- Trim away whitespace from the head and tail of the string.
trim :: String -> String
trim = f . f
   where f = reverse . dropWhile isSpace

-- |
-- Division of integers, rounding up
(//) :: Integral a => a -> a -> a
(//) x y = (x+y-1) `div` y

-- | Difference of sorted listes.
-- Remove elements from the second list from the first.
-- Both lists have to be sorted.
(-=) :: Ord a => [a] -> [a] -> [a] 
(-=) [] _ = []
(-=) xs [] = xs
(-=) (x:xs) (y:ys) | x < y = x:(xs -= (y:ys))
                   | x > y = (x:xs) -= ys
                   | otherwise = xs -= ys

-- * Convenience functions for Maybe

-- | Show a number or «N/A»
showstat :: Show a => Maybe a -> String
showstat Nothing = "N/A"
showstat (Just x) = show x

-- | Get a list from a maybe-list, mapping Nothing to the empty list.
maybeList :: Maybe [a] -> [a]
maybeList = fromMaybe []


-- | Skip Nothing values and apply the give function on Just-objects.
passMaybe :: (Monad m) => (a -> m b) -> Maybe a -> m (Maybe b)
passMaybe _ Nothing = return Nothing
passMaybe g (Just x) = fmap Just $ g x

-- | Build a JSON object from key-value pairs, omitting the fields
-- whose value is null.  Optional fields with no value are thus left
-- out of the output, matching parsers which read them with '.:?';
-- this keeps the written YAML free of null noise.
objectOmittingNull :: [ Pair ] -> Value
objectOmittingNull = Object . filter ( /= Null ) . fromList

-- | A key-value pair which is included only when the condition
-- holds.  This is used with 'objectOmittingNull' to leave fields
-- with default values out of the written JSON, so that the output
-- shows only what differs from the default.
pairIf :: ToJSON a => Bool -> String -> a -> Maybe Pair
pairIf b k v | b = Just (fromString k .= v)
             | otherwise = Nothing

-- | Build a JSON object from optional key-value pairs, dropping
-- both the pairs that are not given and those whose value is
-- null.  This is the standard shape of the 'ToJSON' instances
-- writing human-editable YAML:  optional fields are wrapped in
-- 'Just' or made by 'pairIf', and the nulls left over from
-- optional values are filtered by 'objectOmittingNull'.
objectOmitting :: [ Maybe Pair ] -> Value
objectOmitting = objectOmittingNull . catMaybes

-- | Show a Maybe value, with an empty string for Nothing
maybeShow :: Show a => Maybe a -> String
maybeShow = fromMaybe "" . fmap show

-- * Rendering Numbers


-- | Show a non-zero integer with sign, or an empty string
showBonus :: Int -> String
showBonus x | x > 0 = " +" ++ show x
            | x < 0 = " " ++ show x
            | otherwise = ""

-- | Show an integer with sign
showSigned :: Int -> String
showSigned x | x > 0 = "+" ++ show x
            | otherwise = show x

-- * List Management

-- | Count duplications in a list of books.
countRepetitions :: Eq b
           => [b]       -- ^ Sorted list of books with duplications
           -> [(b,Int)] -- ^ List of unique books with number of repetitions in the input
countRepetitions = f . map ( \b -> (b,1) ) 
   where f [] = []
         f (x:[]) = x:[]
         f (x:y:ys) | fst x /= fst y  = x:f (y:ys)
                    | otherwise = f ((fst x,snd x + snd y):ys)

-- | Remove Nothing elements from a list, and map the Just-elements
-- to the constituent object.
filterNothing :: [Maybe a] -> [a]
filterNothing = f
    where f [] = []
          f (Nothing:xs) = f xs
          f (Just x:xs) = x:f xs

-- | Sort the list and remove duplicates.
uniqueSort :: (Ord a,Eq a) => [a] -> [a]
uniqueSort = f . sort
    where f [] = []
          f (x:[]) = x:[]
          f (x:y:ys) | x == y = f (y:ys)
                     | otherwise = x:f (y:ys)

-- * Convenience functions for Markdown

-- | Set a link for github pages
--
-- This works for Jupyter Books, but other Markdown dialects
-- may require different formatting.
pagesLink :: String -> String
pagesLink lnk = "[](" ++ URI.encode lnk ++ ")"

-- * Plain Text Rendering

-- | Render a list of objects as a comma-separated list on a single
-- line/paragraph.  This works for any instance of `Show`.
commaList :: Show a => [a] -> String
commaList = intercalate ", " . map show

-- | Return the tail of the list, or the empty list if the list is empty.
mtail :: [a] -> [a]
mtail [] = []
mtail (_:xs) = xs

-- | Return the head of the list or Nothing if the list is empty
mhead :: [a] -> Maybe a
mhead [] = Nothing
mhead (x:_) = Just x

-- | Enclose the string in asterixes, indicating italics in Markdown.
-- The idea is to be able to override this function for other output formats.
italic :: String -> String
italic c = "*" ++ (f . f) c ++ "*"
   where f = reverse . dropWhile isSpace

