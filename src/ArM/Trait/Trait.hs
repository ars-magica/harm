{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleInstances #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Trait.Trait
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  The generic Trait type, the Possession types, and the
--                TraitClass interface.
--
-- This module holds the mutually recursive types which cannot be split
-- across modules:
--
-- + the generic `Trait` wrapper, which represents any kind of trait,
--   including possessions;
-- + `Possession`, whose `Staff` field refers back to `Trait`.
--
-- The basic trait types are defined in "ArM.Trait.Core", the book types
-- in "ArM.Trait.Book", and both are re-exported here, so that the
-- module continues to expose the interface of the original, monolithic
-- module.  New code should import the specific module it needs.
--
-- The `TraitClass` class provides the search key (`TraitKey`), wrapping
-- and unwrapping in the generic `Trait` type, and filtering of traits
-- of different types.
--
-----------------------------------Types.------------------------------------------
module ArM.Trait.Trait (
         -- * The split out modules
         module ArM.Trait.Core
         , module ArM.Trait.Book
         -- * Aging and TraitKey
         , module ArM.Trait.Aging
         , module ArM.Trait.TraitKey
         -- * The Trait Types
         , Trait(..)
         , isNone
         -- * Convenience Functions
         , TraitClass(..)
         -- * Possessions
         , Possession(..)
         , Staff(..)
         , defaultPossession
         , LabText(..)
         , visArt
         , wrapBook
         , wrapBooks
         -- ** Magic and Enchantments
         , Enchantment(..)
         -- ** Book databases
         , BookLookup(..)
       ) where


import ArM.Helper
import ArM.Trait.Core
import ArM.Trait.Book
import ArM.Trait.TraitKey
import ArM.Trait.Aging
import ArM.Story
import ArM.Trait.Lab
import ArM.Trait.SpellRecord
import ArM.Trait.Weapon

import ArM.Debug.Trace

import GHC.Generics
import Data.Aeson
import Data.Aeson.Extra
import Data.Aeson.Types
import Data.Text.Lazy  ( fromStrict, unpack )
import Data.Maybe
import Control.Monad
import Control.Applicative ((<|>))
import qualified Data.Map as M

-- * The Trait Type

-- | The `Trait` type represents any kind of character trait, including
-- equipment and other possessions.
data Trait = AbilityTrait Ability
           | CharacteristicTrait Characteristic
           | ArtTrait Art
           | SpellTrait Spell
           | PTraitTrait PTrait         -- ^ Personality Trait
           | ReputationTrait Reputation
           | VFTrait VF                 -- ^ Virtue or flaw
           | ConfidenceTrait Confidence
                   -- ^ Trait with score and points (Confidence, True Faith, etc.)
           | OtherTraitTrait OtherTrait
                   -- ^ Other traits advancing like abilities, e.g. Warping and Decrepitude
           | PossessionTrait Possession -- ^ Movable and transferable property
           | EstateTrait Lab            -- ^ Immovable property, typically lab
           | CombatOptionTrait CombatOption
                   -- ^ Configuration for which combat stats should be calculated
           | AgeTrait Age
           deriving (Show, Eq, Generic)
instance Ord Trait where
     compare x y = compare (traitKey x) (traitKey y)

instance ToJSON Trait where
    -- the ability is the object itself; the other traits are named
    -- by their key, exactly as the parser reads them
    toJSON (AbilityTrait x) = toJSON x
    toJSON (CharacteristicTrait x) = object [ "characteristic" .= x ]
    toJSON (ArtTrait x) = object [ "art" .= x ]
    toJSON (SpellTrait x) = object [ "spell" .= x ]
    toJSON (PTraitTrait x) = object [ "personality" .= x ]
    toJSON (ReputationTrait x) = object [ "reputation" .= x ]
    toJSON (VFTrait x) = object [ "virtue" .= x ]
    toJSON (ConfidenceTrait x) = object [ "confidence" .= x ]
    toJSON (OtherTraitTrait x) = object [ "othertrait" .= x ]
    toJSON (PossessionTrait x) = object [ "possession" .= x ]
    toJSON (EstateTrait x) = object [ "estate" .= x ]
    toJSON (CombatOptionTrait x) = object [ "combat" .= x ]
    toJSON (AgeTrait x) = object [ "age" .= x ]

instance FromJSON Trait where
    parseJSON (Object v) = AbilityTrait <$> parseJSON (Object v)
                         <|> CharacteristicTrait <$> v .: "characteristic"
                         <|> ArtTrait <$> v .: "art"
                         <|> SpellTrait <$> v .: "spell"
                         <|> PTraitTrait <$> v .: "personality"
                         <|> ReputationTrait <$> v .: "reputation"
                         <|> VFTrait <$> v .: "virtue"
                         <|> VFTrait <$> v .: "flaw"
                         <|> ConfidenceTrait <$> v .: "confidence"
                         <|> OtherTraitTrait <$> v .: "othertrait"
                         <|> PossessionTrait <$> v .: "possession"
                         <|> EstateTrait <$> v .: "estate"
                         <|> CombatOptionTrait <$> v .: "combat"
                         <|> AgeTrait <$> v .: "age"
    parseJSON _ = mzero

-- | Is the trait included with a zero count?
isNone :: Trait -> Bool
isNone (VFTrait x) = count x == 0
isNone (PossessionTrait x) = count x == 0
isNone _ = False

-- * The TraitClass interface

-- | 'TraitClass' provides the functions to get the search key (TraitKey),
-- to wrap and unwrap traits in the generic `Trait` type, and to filter
-- traits of different types.
--
-- 'ProtoTrait' and its constituent types may also implement TraitClass
-- but `getTrait` may then always return Nothing.
class TraitClass t where
    -- | Get the key of the trait
    traitKey :: t -> TraitKey
    -- | Wrap the trait as a generic `Trait` object.
    toTrait :: t -> Trait
    -- | Return the specific trait from the generic Trait,
    -- or Nothing if the type does not match.
    getTrait :: Trait -> Maybe t
    -- | Filter the specific kind of traits from a list.
    filterTrait :: [ Trait ] -> [ t ]
    filterTrait = filterNothing . map getTrait

instance TraitClass Trait where
    traitKey (CharacteristicTrait x) = traitKey x
    traitKey (AbilityTrait x) = traitKey x
    traitKey (ArtTrait x) = traitKey x
    traitKey (SpellTrait x) = traitKey x
    traitKey (ReputationTrait x) = traitKey x
    traitKey (VFTrait x) = traitKey x
    traitKey (PTraitTrait x) = traitKey x
    traitKey (OtherTraitTrait x) = traitKey x
    traitKey (ConfidenceTrait x) = traitKey x
    traitKey (PossessionTrait x) = traitKey x
    traitKey (EstateTrait x) = traitKey x
    traitKey (CombatOptionTrait x) = traitKey x
    traitKey (AgeTrait x) = traitKey x
    toTrait = id
    getTrait = Just . id

instance TraitClass Ability where
    traitKey x = AbilityKey $ abilityName x
    toTrait = AbilityTrait
    getTrait (AbilityTrait x) = Just x
    getTrait _ = Nothing
instance TraitClass Art where
    traitKey x = ArtKey $ take 2 $ artName x
    toTrait = ArtTrait
    getTrait (ArtTrait x) = Just x
    getTrait _ = Nothing
instance TraitClass Spell where
    traitKey x = SpellKey (spellFoTe x) (spellLevel x) (spellName x )
    toTrait = SpellTrait
    getTrait (SpellTrait x) = Just x
    getTrait _ = Nothing
instance TraitClass VF where
    traitKey x = VFKey (vfname x) (vfDetail x)
    toTrait = VFTrait
    getTrait (VFTrait x) = Just x
    getTrait _ = Nothing
instance TraitClass PTrait where
    traitKey x = PTraitKey $ ptraitName x
    toTrait = PTraitTrait
    getTrait (PTraitTrait x) = Just x
    getTrait _ = Nothing
instance TraitClass Reputation where
    traitKey x = ReputationKey ( reputationName x ) ( repLocale x )
    toTrait = ReputationTrait
    getTrait (ReputationTrait x) = Just x
    getTrait _ = Nothing
instance TraitClass Characteristic where
    traitKey x = CharacteristicKey ( characteristicName x )
    toTrait = CharacteristicTrait
    getTrait (CharacteristicTrait x) = Just x
    getTrait _ = Nothing
instance TraitClass Confidence where
    traitKey p = ConfidenceKey $ cname p
    toTrait = ConfidenceTrait
    getTrait (ConfidenceTrait x) = Just x
    getTrait _ = Nothing
instance TraitClass OtherTrait where
    traitKey x = OtherTraitKey ( trait x )
    toTrait = OtherTraitTrait
    getTrait (OtherTraitTrait x) = Just x
    getTrait _ = Nothing

instance TraitClass Age where
    traitKey _ = AgeKey
    toTrait = AgeTrait
    getTrait (AgeTrait x) = Just x
    getTrait _ = Nothing

instance TraitClass Possession where
    traitKey x = PossessionKey $ name x
    getTrait (PossessionTrait x) = Just x
    getTrait _ = Nothing
    toTrait = PossessionTrait
instance TraitClass Lab where
    traitKey x = EstateKey $ name x
    getTrait (EstateTrait x) = Just x
    getTrait _ = Nothing
    toTrait = EstateTrait

instance TraitClass CombatOption where
    traitKey x = CombatKey $ combatName x
    getTrait (CombatOptionTrait x) = Just x
    getTrait _ = Nothing
    toTrait = CombatOptionTrait

-- * Book databases

-- | The `BookLookup` class is any type wherein one may look up books by
-- their ID.
class BookLookup h where
   -- | Look up a book by key (String) in a database.
   bookLookup :: h -> HarmKey -> Maybe Possession
   bookLookup db k = lookupBook k db
   -- | Look up a book by key (String) in a database.
   -- This is equivalent to `bookLookup` with the arguments swapped
   lookupBook :: HarmKey -> h -> Maybe Possession
   lookupBook k db = bookLookup db k

instance (BookLookup h) => BookLookup [h] where
   lookupBook k = foldl mplus Nothing . map (\ x -> bookLookup x k)
instance BookLookup Possession where
   bookLookup bk k | k == harmKey bk = Just bk
                   | length bs > 0 = Just bk
                   | otherwise = Nothing
       where bs = filter ( (==k) . harmKey ) $ bookTexts bk

-- | Wrap a book as a possession.
wrapBook :: Book -> Possession
wrapBook b = defaultPossession
              { bookTexts = [ b ]
              , itemCount = bookCount b
              }

-- | Wrap a list of books as possessions.
wrapBooks :: [Book] -> [Possession]
wrapBooks = map wrapBook

-- | A book database is a map from book ID to book.  Books are looked
-- up by their 'HarmKey' and returned wrapped as a possession.
instance BookLookup (M.Map String Book) where
    bookLookup db (BookKey s) = wrapBook <$> M.lookup s db
    bookLookup _ _ = Nothing

-- * Possession

-- |
-- == Weapons and other Possessions


instance KeyObject Possession where
   harmKey = ItemKey . name

-- | A `Possession` is any kind of device that can be acquired, lost,
-- given, or traded.  It is treated like inherent traits in the data
-- model.  Possessions comprise weapons, armour, vis, magic devices,
-- equipment, and any physical object that should be recorded
-- on the characters sheet.
data Possession = Possession
     { itemName :: Maybe String      -- ^ Name identifying the unique item
     , bookTexts :: [ Book ]         -- ^ List of included texts, if the item is a Book
     , qualityBonus :: Int
          -- ^ quality bonus applies to book stats when a copy has non-standard
          -- quality due to fast copying, high skill, or other factors.
     , labTexts :: [ LabText ]       -- ^ List of lab texts in the iten (scroll/book)
     , weaponStats :: [ Weapon ]     -- ^ List of applicable Weapon stat objects
     , weapon :: [ String ]          -- ^ List of standard weapon stats that apply
     , armourStats :: [ Armour ]     -- ^ List of applicable Weapon stat objects
     , armour :: [ String ]          -- ^ List of standard weapon stats that apply
     , enchantment :: Enchantment
     , itemDescription :: [ String ] -- ^ Description of the Item
     , itemComment :: [ String ]     -- ^ Comments, supplementing the description
     , itemArt :: Maybe String       -- ^ Relevant art if the item is raw vis
     , pawns :: Int                  -- ^ pawns of vis per item
     , visTime :: Maybe Season -- ^ time of harvest for a vis source
     , visYield :: Int               -- ^ pawns of vis per year for a vis source
     , acTo :: Maybe String
     , silver :: Int
        -- ^ Money in mythic pounds.  This should not be used to record the value,
        -- but to indicate that the possession is coins.
     , silverYield :: Int
        -- ^ Annual income in mythic pounds
     , itemCount :: Int              -- ^ Number of items possessed, default 1.
     , staff :: Maybe Staff
     , itemDate :: SeasonTime        -- ^ Time of creation
     , uniqueItem :: Bool
     , bookRef :: Maybe String
        -- ^ ID of a book in the central book database; resolved to a
        -- proper book in `bookTexts` when the saga is loaded
     }
    deriving ( Ord, Eq, Generic )
defaultPossession :: Possession
defaultPossession = Possession
     { itemName = Nothing
     , bookTexts = []
     , qualityBonus = 0
     , labTexts = []
     , weaponStats = []
     , weapon = []
     , armourStats = []
     , armour = []
     , enchantment = MundaneItem
     , itemDescription = []
     , itemComment = []
     , itemArt = Nothing
     , pawns = 0
     , visTime = Nothing
     , visYield = 0
     , acTo = Nothing
     , silver = 0
     , silverYield = 0
     , staff = Nothing
     , itemCount = 1
     , itemDate = NoTime
     , uniqueItem = False
     , bookRef = Nothing
     }

data Enchantment = LesserItem MagicEffect
                 | GreaterDevice Int [ MagicEffect ]
                 | Talisman { talismanCapacity :: Int
                            , talismanEffects :: [ MagicEffect ]
                            , talismanAttunements :: [ String ]
                            }
                 | ChargedItem Int MagicEffect
                 | MundaneItem
    deriving ( Ord, Eq, Generic )

instance ToJSON Enchantment where
    toJSON (LesserItem e) = object [ "lesseritem" .= e ]
    toJSON (GreaterDevice c es) = object [ "viscapacity" .= c
                                         , "effects" .= es ]
    toJSON (Talisman c es as) = object [ "talisman" .= c
                                       , "effects" .= es
                                       , "attunements" .= as ]
    toJSON (ChargedItem c e) = object [ "charged" .= c, "effect" .= e ]
    -- MundaneItem has no representation on file; the possession
    -- encoder omits the enchantment key for mundane items.
    toJSON MundaneItem = Null

enchantmentName :: Enchantment -> String
enchantmentName (LesserItem e) = effectName e
enchantmentName (ChargedItem _ e) = effectName e
enchantmentName (GreaterDevice _ (e:_)) = effectName e
enchantmentName (Talisman _ _ _) = "Talisman"
enchantmentName _ = ""

parseLesser :: Object -> Parser Enchantment
parseLesser v = LesserItem
        <$> v .: "lesseritem"

parseGreater :: Object -> Parser Enchantment
parseGreater v = GreaterDevice
        <$> v .: "viscapacity"
        <*> v `parseCollapsedList` "effects"
parseTalisman :: Object -> Parser Enchantment
parseTalisman v = Talisman
        <$> v .: "talisman"
        <*> v `parseCollapsedList` "effects"
        <*> v `parseCollapsedList` "attunements"
parseCharged :: Object -> Parser Enchantment
parseCharged v = ChargedItem
        <$> v .: "charged"
        <*> v .: "effect"

instance FromJSON Enchantment where
    parseJSON (Object v) = foldl mplus (parseLesser v)
       [ (parseGreater v), (parseTalisman v), (parseCharged v) ]
    parseJSON _ = mzero

visArt :: Possession -> Maybe String
visArt = itemArt

-- | Name of the 'Possession' item, inferring it from constituent data
-- if the 'Possession' has no name of its own.
inferItemName :: Possession -> Maybe String
inferItemName = foldl mplus Nothing . inferItemNameCandidates

inferItemNameCandidates :: Possession -> [Maybe String]
inferItemNameCandidates ob = map ($ ob) itemNames
itemNames :: [ Possession -> Maybe String ]
itemNames = [ enchantedName
            , mhead . weapon
            , mhead . armour
            , fmap name . mhead . bookTexts
            , fmap ( "AC to " ++ ) . visArt
            , fmap ( ++ " vis" ) . acTo ]

enchantedName :: Possession -> Maybe String
enchantedName = f . enchantment
   where f MundaneItem = Nothing
         f x = Just $ enchantmentName x

instance StoryObject Possession where
   name ob = f $ itemName  ob
        where f (Just x) = x
              f Nothing = fromMaybe "Unnamed Item" $ inferItemName ob
   setName n x = x { itemName = Just n }
   narrative ob = itemDescription ob
   addNarrative s x = x { itemDescription = s:narrative x }
   comment ob = itemComment ob
   addComment s x = x { itemComment = s:comment x }

instance Countable Possession where
   count ob = itemCount ob
   addCount ob n  = ob { itemCount = itemCount ob + n }

instance ToJSON Possession where
    toJSON x = objectOmittingNull . catMaybes $
        [ Just ("name" .= itemName x)
        , pairIf (not (null (bookTexts x))) "books" (bookTexts x)
        , pairIf (qualityBonus x /= 0) "bonus" (qualityBonus x)
        , pairIf (not (null (labTexts x))) "labtexts" (labTexts x)
        , pairIf (not (null (weaponStats x))) "weaponStats" (weaponStats x)
        , pairIf (not (null (weapon x))) "weapon" (weapon x)
        , pairIf (not (null (armourStats x))) "armourStats" (armourStats x)
        , pairIf (not (null (armour x))) "armour" (armour x)
        , pairIf (enchantment x /= MundaneItem) "enchantment" (enchantment x)
        , pairIf (not (null (itemDescription x))) "description" (itemDescription x)
        , pairIf (not (null (itemComment x))) "comment" (itemComment x)
        , Just ("art" .= itemArt x)
        , pairIf (pawns x /= 0) "pawns" (pawns x)
        , Just ("harvest" .= visTime x)
        , pairIf (visYield x /= 0) "yield" (visYield x)
        , Just ("acTo" .= acTo x)
        , pairIf (silver x /= 0) "silver" (silver x)
        , pairIf (silverYield x /= 0) "income" (silverYield x)
        , pairIf (itemCount x /= 1) "count" (itemCount x)
        , Just ("staff" .= staff x)
        , pairIf (itemDate x /= NoTime) "date" (itemDate x)
        , pairIf (uniqueItem x) "unique" (uniqueItem x)
        , Just ("book" .= bookRef x)
        ]

instance FromJSON Possession where
    parseJSON (String t) = pure $ setName (unpack (fromStrict t)) defaultPossession
    parseJSON (Object v) = (parseOtherPossession v)
    parseJSON _ = mzero

parseOtherPossession :: Object -> Parser Possession
parseOtherPossession v = Possession
       <$> v .:? "name"
       <*> v `parseCollapsedList` "books"
       <*> v .:? "bonus" .!= 0
       <*> v `parseCollapsedList` "labtexts"
       <*> v .:? "weaponStats" .!= []
       <*> v `parseCollapsedList` "weapon"
       <*> v .:? "armourStats" .!= []
       <*> v `parseCollapsedList` "armour"
       <*> v .:? "enchantment" .!= MundaneItem
       <*> v `parseCollapsedList` "description"
       <*> v `parseCollapsedList` "comment"
       <*> v .:? "art"
       <*> v .:? "pawns"  .!= 0
       <*> v .:? "harvest"
       <*> v .:? "yield"  .!= 0
       <*> v .:? "acTo"
       <*> v .:? "silver" .!= 0
       <*> v .:? "income" .!= 0
       <*> v .:? "count" .!= 1
       <*> v .:? "staff"
       <*> v .:? "date"  .!= NoTime
       <*> v .:? "unique"  .!= False
       <*> v .:? "book"

data Staff = Specialist [ Trait ]
           | Servant | Teamster | Labourer
           | CovenGrog [ Trait ]
   deriving (Show, Generic, Eq, Ord)

instance ToJSON Staff where
    toJSON (Specialist ts) = object [ "specialist" .= ts ]
    toJSON (CovenGrog ts) = object [ "grog" .= ts ]
    toJSON Servant = toJSON ("servant" :: String)
    toJSON Teamster = toJSON ("teamster" :: String)
    toJSON Labourer = toJSON ("labourer" :: String)
instance FromJSON Staff where
    parseJSON (String v) = specialist $ unpack $ fromStrict v
        where specialist "servant" = pure Servant
              specialist "teamster" = pure Teamster
              specialist "labourer" = pure Labourer
              specialist x = fail ("Unrecognised staff: " ++ x)
    parseJSON (Object v) = (Specialist <$> v .: "specialist")
                         <|> (CovenGrog <$> v .: "grog" )
    parseJSON _ = mzero

instance Show Possession where
    show p = name p ++ cnt
       where cnt | count p == 1 = ""
                 | otherwise = " (" ++ show (count p) ++ ")"


data LabText = Device MagicEffect | SpellText SpellRecord
    deriving ( Ord, Eq, Generic )
instance ToJSON LabText where
    toJSON (Device e) = object [ "device" .= e ]
    toJSON (SpellText s) = object [ "spell" .= s ]
instance FromJSON LabText where
    parseJSON (Object v) = (Device <$> v .: "device")
                         <|> (SpellText <$> v .: "spell")
    parseJSON _ = trace "Failed to read LabText" mzero
