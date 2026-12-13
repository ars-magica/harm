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
         -- * Reading from File
         , readBookFile
         , bookKeySource
       ) where

import ArM.Story
import ArM.Trait.TraitKey
import ArM.Helper
import Data.Aeson.Generic ( readKeyedObjects )

import Data.Maybe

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
instance ToJSON BookStats where
    toJSON b = objectOmittingNull . catMaybes $
        [ pairIf (topic b /= NoTrait) "topic" (topic b)
        , Just ("level" .= bookLevel b)
        , Just ("quality" .= quality b)
        , pairIf (reread b /= 1) "reread" (reread b)
        ]
instance FromJSON BookStats where
    parseJSON = withObject "BookStats" $ \v -> BookStats
        <$> v .:? "topic" .!= NoTrait
        <*> v .:? "level"
        <*> v .:? "quality"
        <*> v .:? "reread"  .!= 1
instance Show BookStats where
    show b = k ++ ' ':l ++ q
        where k = show $ topic b
              q | Just v <- quality b = 'Q':show v
                | otherwise = ""
              l | Just v <- bookLevel b = 'L':show v
                | otherwise = ""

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
instance ToJSON Book where
    toJSON b = objectOmittingNull . catMaybes $
        -- empty keys and titles are written out:  they differ from
        -- the defaults used when the field is absent
        [ pairIf (bookID b /= "No ID") "bookID" (bookID b)
        , pairIf (bookTitle b /= "No title") "title" (bookTitle b)
        , pairIf (not (null (bookStats b))) "stats" (bookStats b)
        , pairIf (bookAuthor b /= "N/A") "creator" (bookAuthor b)
        , pairIf (bookDate b /= NoTime) "date" (bookDate b)
        , Just ("location" .= bookLocation b)
        , pairIf (not (null (bookNarrative b))) "narrative" (bookNarrative b)
        , pairIf (not (null (bookAnnotation b))) "comment" (bookAnnotation b)
        , Just ("language" .= bookLanguage b)
        , pairIf (bookCount b /= 1) "count" (bookCount b)
        ]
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

-- | A default book object, providing defaults for fields not
-- available in the data files.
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

-- * Reading from File

-- | A name to generate a book key from, for books that have no
-- bookID: the title if the book has one, otherwise the description
-- of its first stats entry, e.g. @Intrigue Q9@.
bookKeySource :: Book -> String
bookKeySource b | not (null tit) = tit
                | otherwise = maybe "" show (mhead (bookStats b))
  where tit = trim $ bookTitle b

-- | Read a list of books from a YAML or JSON file.
--
-- Books without a bookID get a key generated from the title or the
-- first stats entry, as given by 'bookKeySource'; the generated key
-- is written into the book, so that it can be referred to and read.
readBookFile :: String -- ^ filename
             -> IO [Book]
readBookFile fn = do
    rs <- readKeyedObjects "bookID" bookKeySource fn
    mapM dec rs
  where
    dec (_, o, _) = case fromJSON (Object o) of
        Success b -> return b
        Error msg -> do
            putStrLn ("ERROR [readBookFile] " ++ fn ++ ": " ++ msg)
            error "failed to decode book record"
