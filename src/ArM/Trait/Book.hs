{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Trait.Book
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net>
--
-- Description :  The Book types and functions to read books from file.
--
-- A book is an original manuscript; antologies and copies are handled
-- as `Possession` objects in "ArM.Trait.Trait".
--
-----------------------------------Types.------------------------------------------
module ArM.Trait.Book (
         -- * Book Types
         BookStats(..)
         , Book(..)
         , defaultBook
         -- * CSV Reading
         , readBookCSV
       ) where

import ArM.Story
import ArM.Trait.TraitKey
import ArM.Helper
import qualified ArM.Trait.RawBook as IB

import ArM.Debug.Trace

import Data.Maybe
import Data.Text       (splitOn, unpack, pack)
import Text.Read             (readMaybe)

import GHC.Generics
import Data.Aeson
import Data.Aeson.Extra

-- * Book Types

-- | The stats of a book as required for advancement mechanics.
data BookStats = BookStats
         { topic :: TraitKey
         , bookLevel :: Maybe Int
         , quality :: Maybe Int
         , reread :: Int
            -- ^ Number of tractatus in the text.  This is normally 1
            -- and ignored for any text but tractatus, but there are a
            -- few canon examples of texts that count as multiple tractatus.
       }  deriving (Eq,Generic)
instance Ord BookStats where
   compare a b | topic a /= topic b = compare (topic a) (topic b)
   compare a b | bookLevel a /= bookLevel b = compare (bookLevel b) (bookLevel a)
   compare a b | quality a /= quality b = compare (quality b) (quality a)
   compare a b | otherwise = compare (reread b) (reread a)
instance ToJSON BookStats
instance FromJSON BookStats where
    parseJSON = withObject "BookStats" $ \v -> BookStats
        <$> v .:? "topic" .!= NoTrait
        <*> v .:? "level"
        <*> v .:? "quality"
        <*> v .:? "reread"  .!= 1
instance Show BookStats where
    show b = k ++ ' ':l ++ q
        where k = show $ topic b
              q | isNothing (quality b) = ""
                | otherwise = 'Q':show (fromJust $ quality b)
              l | isNothing (bookLevel b) = ""
                | otherwise = 'L':show (fromJust $ bookLevel b)

-- | A book is an original manuscript.  Antologies and copies are
-- handled as Possession objects.
--
-- A book may have one or more `BookStat` values.  A copy may or may
-- not have book stats.  If it does not, it inherits stats from the original.
data Book = Book
     { bookID :: String
     , bookTitle :: String
     , bookStats :: [ BookStats ] -- ^ list of stats per topic covered
     , bookAuthor :: String      -- ^ Creator of the copy or manuscript
     , bookDate :: SeasonTime     -- ^ Time the copy was made
     , bookLocation :: Maybe String     -- ^ Location where the book was written or copied
     , bookNarrative :: [ String ]   -- ^ Additional information in free text
     , bookAnnotation :: [ String ]   -- ^ Additional information in free text
     , bookLanguage  :: Maybe String  -- ^ Language of the book
     , bookCount :: Int
     -- ^ Number of copies. This should only be used when reading a book database.
     -- In a `Possession` object, the count is handled by `itemCount`.
     } deriving (Eq,Generic,Show)
instance Ord Book where
    compare a b | bookStats a /= bookStats b = compare (bookStats a) (bookStats b)
                | otherwise = compare (bookTitle a) (bookTitle b)
instance Countable Book where
    count = bookCount
    addCount b n = b { bookCount = bookCount b + n }
instance KeyObject Book where
   harmKey = BookKey . bookID
instance StoryObject Book where
    name book = tis ++ aus ++ dat
     where aut = trim $ bookAuthor book
           aus | aut == "" = ""
               | otherwise = " by " ++ aut
           tit' = trim $ bookTitle book
           tit | tit' /= "" = tit'
               | otherwise = fromMaybe "No title" $ mhead bks
           bks = map show (bookStats book)
           tis | tit == "" = ""
               | otherwise = "*" ++ tit ++ "*"
           dat = " (" ++ show (bookDate book) ++ ")"
    narrative = bookNarrative
    comment = bookAnnotation
instance ToJSON Book
instance FromJSON Book where
    parseJSON = withObject "Book" $ \v -> Book
        <$> v .:? "bookID" .!= "No ID"
        <*> v .:? "title" .!= "No title"
        <*> v `parseCollapsedList` "stats"
        <*> v .:? "creator" .!= "N/A"
        <*> v .:? "date" .!= NoTime
        <*> v .:? "location"
        <*> v  `parseCollapsedList` "narrative"
        <*> v  `parseCollapsedList` "comment"
        <*> v .:? "language"
        <*> v .:? "count"  .!= 1

-- | A default book object, providing defaults for fields not available in the CSV format.
defaultBook :: Book
defaultBook = Book
     { bookID = ""
     , bookTitle = ""
     , bookStats = [ ]
     , bookAuthor = ""
     , bookDate = NoTime
     , bookLocation = Nothing
     , bookNarrative = []
     , bookAnnotation = []
     , bookLanguage = Nothing
     , bookCount = 1 }

-- * CSV Reading

-- | Translate from the `RawBook` format used by the CSV parser to
-- the `Book` format.
fromRawBook :: IB.RawBook -> Book
fromRawBook rb =
      defaultBook { bookID = IB.key  rb
                , bookTitle = IB.title rb
                , bookStats = [ makeBookStats (IB.traittype rb) (IB.trait rb) (IB.stats rb) ]
                , bookAuthor = IB.creator rb
                , bookAnnotation = [ IB.comment rb ]
                , bookCount = IB.copies rb
                , bookLanguage = Just $ IB.language rb
                }

-- | Parse the given file and return a list of books.
readBookCSV :: String -> IO [Book]
readBookCSV fn = IB.readBookCSV fn >>= return . map fromRawBook

-- * CSV helpers

readStats :: String -> (Maybe Int, Maybe Int)
readStats "" = trace "empty book stats" (Nothing, Nothing)
readStats "Spell" = trace "empty book stats" (Nothing, Nothing)
readStats (' ':xs) = readStats xs
readStats ('Q':xs) = (Nothing, Just $ readMaybeInt xs)
readStats ('L':xs) = (mhead ys, ql ys)
        where ys = map ( readMaybeInt . unpack ) $ splitOn "Q" $ pack xs
              ql (_:x:_) = Just x
              ql _ = Nothing
readStats x = trace ( "no parse: " ++ x ) (Nothing, Nothing)

readMaybeInt :: String -> Int
readMaybeInt = fromMaybe (-1) . readMaybe

readTopic :: String -> String -> TraitKey
readTopic x y = readTopic' (trim x) (trim y)
readTopic' :: String -> String -> TraitKey
readTopic' "Art" y  = ArtKey y
readTopic' "Ability" y  = AbilityKey y
readTopic' _ y  = AbilityKey $ trim y


makeBookStats :: String   -- ^ trait type
              -> String   -- ^ trait label
              -> String   -- ^ Stat String
              -> BookStats -- ^ Book stat object
makeBookStats x y z = BookStats
         { topic =  readTopic x y
         , quality = q
         , bookLevel = l
         , reread = 1
         } where (l,q) = readStats z
