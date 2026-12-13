{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Story.HarmObject
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
-- 
-- Description :  Classes and keys to provide generic interfaces to types.
--
-- The purpose of this module is to provide a consistent interface and 
-- structure to different parts of the data model.  This includes
-- + The `HarmKey` type used to index arbitrary hArM objects.
--     + Presently, this does not include traits, which has its own
--       `TraitKey`
-- + Classes to provide common APIs
--
-----------------------------------------------------------------------------
module ArM.Story.HarmObject ( HarmKey(..)
                            , HarmObject(..)
                            , KeyObject(..)
                            , StoryObject(..)
                            , Countable(..)
                            , compareKey
                            ) where

import Data.Aeson
import Data.Aeson.Types
import Control.Monad
import Data.List
import GHC.Generics

import ArM.Debug.Trace
import ArM.Story.Calendar


-- | A unique identifier for objects.
-- It is made quite generic to support a class `KeyObject` of keyed objects
-- without enabling multi-parameter classes.
data HarmKey = BookKey String 
           | ItemKey String
           | CharacterKey String
           | CovenantKey String
           | LabKey String
           | NoObject
           deriving ( Eq, Ord, Generic )

parseBookKey :: Object -> Parser HarmKey
parseBookKey v = BookKey <$> v .:  "book"
parseItemKey :: Object -> Parser HarmKey
parseItemKey v = ItemKey <$> v .:  "possession"
parseCharacterKey :: Object -> Parser HarmKey
parseCharacterKey v = CharacterKey <$> v .:  "character"
parseCovenantKey :: Object -> Parser HarmKey
parseCovenantKey v = CovenantKey <$> v .:  "covenant"
parseLabKey :: Object -> Parser HarmKey
parseLabKey v = LabKey <$> v .:  "lab"
parseHarmKey :: Object -> Parser HarmKey
parseHarmKey v = foldr mplus (pure NoObject)
          [ (parseBookKey v), (parseItemKey v)
          , (parseCharacterKey v), (parseCovenantKey v) , (parseLabKey v) ]

instance ToJSON HarmKey where
    toJSON (BookKey x) = object [ "book" .= x ]
    toJSON (ItemKey x) = object [ "possession" .= x ]
    toJSON (CharacterKey x) = object [ "character" .= x ]
    toJSON (CovenantKey x) = object [ "covenant" .= x ]
    toJSON (LabKey x) = object [ "lab" .= x ]
    -- NoObject has no representation on file; an empty object
    -- parses back as NoObject.
    toJSON NoObject = object [ ]
instance FromJSON HarmKey where
    parseJSON = withObject "HarmKey" parseHarmKey 

instance Show HarmKey where
       show (BookKey x ) = "Book: " ++ x
       show (ItemKey x ) = "Item: " ++ x
       show (CharacterKey x) = "Character: " ++ x
       show (CovenantKey x) = "Covenant: " ++ x
       show (LabKey x) = "Lab: " ++ x
       show NoObject = "No Such Object"


-- | Class of types that can be indexed by `HarmKey` objects.
class KeyObject h where
   -- | Return the unique key of the object
   harmKey :: h -> HarmKey
   -- | Find an object by key in a list.
   harmFind :: HarmKey -> [h] -> Maybe h
   harmFind k = find ( (==k) . harmKey )
   -- | Find an object by key in a list.
   harmFilter :: HarmKey -> [h] -> [h]
   harmFilter k = filter ( (==k) . harmKey )

   -- | Sorty objects by `HarmKey`
   sortOnKey :: [h] -> [h]
   sortOnKey = sortOn harmKey

-- | Compare to objects by their `HarmKey`.
compareKey :: (KeyObject a,KeyObject b) => a -> b -> Ordering
compareKey x y = compare (harmKey x) (harmKey y)

-- |
-- The `HarmObject` class establishes a common interface for `Covenant` and
-- `Character`.
class (Timed h,StoryObject h) => HarmObject h where
    -- | String identifying the object and its state
    stateName :: h -> String
    stateName x = name x ++ " (" ++ show (season x) ++ ")"

    -- | Is the character state still at Game Start?
    isGameStart :: h -> Bool
    isGameStart = (==GameStart) . season

-- | Class for countable objects.
-- Defaults assume a non-countable object, with count equal to one, and
-- adding to the count is an error. 
class Countable c where
   -- | Number of copies of the object
   count :: c -> Int
   count _ = 1
   -- | Increase the count by the given number
   addCount :: c   -- ^ Object to update
            -> Int -- ^ Increment
            -> c   -- ^ Updated object
   addCount x _ = trace "Cannot add count to unique objects." x

-- | Common interface for objects that have a narrative aspect.
class StoryObject ob where
   -- | The name could be the title of the story or other unique identifier.
   name :: ob -> String
   setName :: String -> ob -> ob
   setName _ _ = error "Cannot set name on this StoryObject"
   -- | Description focusing on a narrative feel.
   narrative :: ob -> [ String ]
   narrative _ = []
   -- | Remarks that do not fit in a narrative style, e.g. mechanics.
   comment :: ob -> [ String ]
   comment _ = []

   -- | add a narrative to the given object
   addNarrative :: String -> ob -> ob
   addNarrative _ = id
   -- | add a comment to the given object
   addComment :: String -> ob -> ob
   addComment _ = id

   -- | Add a list of narratives to the given object.  The new texts
   -- come first, in order, before any narrative the object already
   -- has;  this is the merge order used when a trait is advanced.
   addNarratives :: [ String ] -> ob -> ob
   addNarratives = flip ( foldr addNarrative )
   -- | Add a list of comments to the given object, like
   -- 'addNarratives'.
   addComments :: [ String ] -> ob -> ob
   addComments = flip ( foldr addComment )



