{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Trait.TraitKey
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
-- 
-- Description :  TraitKey type used to index and sort traits.
--
-- We use `TraitKey` objects to reference arbitrary traits in a variety
-- of contexts.  It is conceptually simple, but the ordering takes some
-- coding to handle all the different kinds of traits.  To avoid
-- cluttering, it is kept as a separate module.
--
-- JSON support is provided, where most traits are represented as an
-- object of the form { kind : trait } or `{ "art" : "Creo" }`.
-- Only a few traits require additional information to disambiguate.
--
-----------------------------------------------------------------------------
module ArM.Trait.TraitKey ( 
      -- * The TraitKey type
      TraitKey(..)
      -- * Convenience functions
      , fote
      , isSpell
      , isVF
      , artKey
      , artLongName
      , spellKeyName
      ) where

import ArM.Helper
import Data.Maybe
import Data.List
import Data.Aeson
import GHC.Generics


-- | A unique identifier for traits.
-- It implement the `Ord` class, with canonical ordering on characteristics
-- and arts.
data TraitKey = AbilityKey String
           | CharacteristicKey String
           | ArtKey String
           | SpellKey String Int String 
           | PTraitKey String
           | ReputationKey String String
           | VFKey String String
           | ConfidenceKey String
           | OtherTraitKey String
           | PossessionKey String
           | EstateKey String
           | CombatKey String
           | AgeKey
           | NoTrait
           deriving ( Generic )

instance Eq TraitKey where
           (==) (CharacteristicKey x) (CharacteristicKey y) = x == y
           (==) (AbilityKey x) (AbilityKey y) = x == y
           (==) (ArtKey x) (ArtKey y) = take 2 x == take 2 y
           (==) (SpellKey x y z) (SpellKey x' y' z') = x==x' && y==y' && z==z'
           (==) (PTraitKey x) (PTraitKey y) = x == y
           (==) (ReputationKey x y) (ReputationKey x' y') = x==x' && y==y'
           (==) (VFKey x y) (VFKey x' y') = x==x' && y==y'
           (==) (ConfidenceKey x) (ConfidenceKey y) = x == y
           (==) (OtherTraitKey x) (OtherTraitKey y) = x == y
           (==) (PossessionKey x) (PossessionKey y) = x==y
           (==) (EstateKey x) (EstateKey y) = x==y
           (==) (CombatKey x) (CombatKey y)  = x==y
           (==) AgeKey AgeKey = True
           (==) NoTrait NoTrait = True
           (==) _ _ = False
instance Show TraitKey where
           show (CharacteristicKey x) = x
           show (AbilityKey x) = x
           show (ArtKey x) = x
           show (SpellKey x y z) = fote x ++ show y ++ " " ++ z
           show (PTraitKey x) = "Personality Trait: " ++ x
           show (ReputationKey x y) = x ++ " [" ++ y ++ "]"
           show (VFKey x y) = x ++ " [" ++ y ++ "]"
           show (ConfidenceKey x) = x
           show (OtherTraitKey x) = x
           show (PossessionKey x) = "Possession: " ++ x
           show (EstateKey x) = "Estate: " ++ x
           show (CombatKey x) = "Combat Option: " ++ x
           show AgeKey = "Age Trait"
           show NoTrait = "No Trait"
instance Ord TraitKey where
   compare (AbilityKey x) (AbilityKey y) = compare x y
   compare (CharacteristicKey x) (CharacteristicKey y) = compare (charIdx x) (charIdx y)
   compare (ArtKey x) (ArtKey y) = compare (artIdx x) (artIdx y)
   compare (SpellKey x1 x2 x3) (SpellKey y1 y2 y3) = compare (x1,x2,x3) (y1,y2,y3)
   compare (PTraitKey x) (PTraitKey y) = compare x y
   compare (ReputationKey x1 x2) (ReputationKey y1 y2) = compare (x1,x2) (y1,y2)
   compare (VFKey x1 x2) (VFKey y1 y2) = compare (x1,x2) (y1,y2)
   compare (ConfidenceKey x) (ConfidenceKey y) = compare x y
   compare (OtherTraitKey x) (OtherTraitKey y) = compare x y
   compare (PossessionKey x) (PossessionKey y) = compare x y
   compare (EstateKey x) (EstateKey y) = compare x y
   compare (CombatKey x) (CombatKey y) = compare x y
   compare AgeKey AgeKey = EQ
   compare NoTrait NoTrait = EQ
   compare (AbilityKey _) _ = LT
   compare _ (AbilityKey _) = GT
   compare (CharacteristicKey _) _ = LT
   compare _ (CharacteristicKey _) = GT
   compare (ArtKey _) _ = LT
   compare _ (ArtKey _) = GT
   compare (SpellKey _ _ _) _ = LT
   compare _ (SpellKey _ _ _) = GT
   compare (PTraitKey _) _ = LT
   compare _ (PTraitKey _) = GT
   compare (ReputationKey _ _) _ = LT
   compare _ (ReputationKey _ _) = GT
   compare (VFKey _ _) _ = LT
   compare _ (VFKey _ _) = GT
   compare (ConfidenceKey _) _ = LT
   compare _ (ConfidenceKey _) = GT
   compare (OtherTraitKey _) _ = LT
   compare _ (OtherTraitKey _) = GT
   compare (PossessionKey _) _ = LT
   compare _ (PossessionKey _) = GT
   compare (EstateKey _) _ = LT
   compare _ (EstateKey _) = GT
   compare (CombatKey _) _ = LT
   compare _ (CombatKey _) = GT
   compare AgeKey _ = LT
   compare _ AgeKey = GT
   -- compare AgeKey _ = GT
   -- compare _ AgeKey = LT

-- | List of arts defined in *Ars Magica*
artIdx :: String -> Int
artIdx = artIdx' . take 2

-- | Auxiliary for 'artIdx'
artIdx' :: String -> Int
artIdx' "Cr" = 1
artIdx' "In" = 2
artIdx' "Mu" = 3
artIdx' "Pe" = 4
artIdx' "Re" = 5
artIdx' "An" = 11
artIdx' "Aq" = 12
artIdx' "Au" = 13
artIdx' "Co" = 14
artIdx' "He" = 15
artIdx' "Ig" = 16
artIdx' "Im" = 17
artIdx' "Me" = 18
artIdx' "Te" = 19
artIdx' "Vi" = 20
artIdx' _    = 100

charIdx :: String -> Int
charIdx "Int" = 1
charIdx "Per" = 2
charIdx "Pre" = 3
charIdx "Com" = 4
charIdx "Str" = 5
charIdx "Sta" = 6
charIdx "Dex" = 7
charIdx "Qik" = 8
charIdx _ = 9

-- | The keys are written in the same form as the `ProtoTrait`
-- parser reads them, see "ArM.Types.Advancement.ProtoTrait";
-- `PossessionKey`, `EstateKey`, and `CombatKey` have no file
-- representation of their own and are only named after their
-- trait objects.
instance ToJSON TraitKey where
    toJSON (AbilityKey x) = object [ "ability" .= x ]
    toJSON (CharacteristicKey x) = object [ "characteristic" .= x ]
    toJSON (ArtKey x) = object [ "art" .= x ]
    toJSON (SpellKey x y z) = objectOmittingNull . catMaybes $
        [ Just ("spell" .= z)
        , pairIf (y /= 0) "level" y
        -- the key holds the form/technique string reversed
        , pairIf (fote x /= "TeFo") "tefo" (fote x)
        ]
    toJSON (PTraitKey x) = object [ "ptrait" .= x ]
    toJSON (ReputationKey x y) = objectOmittingNull . catMaybes $
        [ Just ("reputation" .= x)
        , pairIf (y /= "--") "locale" y
        ]
    toJSON (VFKey x y) = objectOmittingNull . catMaybes $
        [ Just ("virtue" .= x)
        , pairIf (y /= "") "detail" y
        ]
    toJSON (ConfidenceKey x) = object [ "confidence" .= x ]
    toJSON (OtherTraitKey x) = object [ "other" .= x ]
    toJSON (PossessionKey x) = object [ "possession" .= x ]
    toJSON (EstateKey x) = object [ "lab" .= x ]
    toJSON (CombatKey x) = object [ "combat" .= x ]
    -- AgeKey and NoTrait have no representation on file; an empty
    -- object parses back as NoTrait.
    toJSON _ = object [ ]
instance FromJSON TraitKey where
    parseJSON = fmap convertProtoKey . parseJSON

-- | Intermediate type used in the JSON parser for `TraitKey`.
data ProtoKey = ProtoKey
   { ability :: Maybe String
   , characteristic :: Maybe String
   , art :: Maybe String
   , spell :: Maybe String
   , spellLevel :: Maybe Int 
   , detail :: Maybe String 
   , personality :: Maybe String
   , reputation :: Maybe String 
   , vf :: Maybe String 
   , confidence :: Maybe String
   , other :: Maybe String
   , special :: Maybe String
   , possession :: Maybe String
   , lab :: Maybe String
   , combat :: Maybe String
   }
   deriving ( Eq, Generic )

instance FromJSON ProtoKey where
    parseJSON = withObject "ProtoKey" $ \v -> ProtoKey
        <$> v .:? "ability" 
        <*> v .:? "characteristic" 
        <*> v .:? "art" 
        <*> v .:? "spell" 
        <*> v .:? "spellLevel" 
        <*> v .:? "detail" 
        <*> v .:? "personality" 
        <*> v .:? "reputation" 
        <*> v .:? "vf" 
        <*> v .:? "confidence" 
        <*> v .:? "other" 
        <*> v .:? "special" 
        <*> v .:? "possession" 
        <*> v .:? "lab" 
        <*> v .:? "combat" 

-- | Auxiliary function for the JSON parser for `TraitKey`.
convertProtoKey :: ProtoKey -> TraitKey
convertProtoKey p 
  | Just x <- ability p = AbilityKey x
  | Just x <- art p = ArtKey x
  | Just x <- characteristic p = CharacteristicKey x
  | Just x <- spell p = SpellKey x (fromMaybe (-1) $ spellLevel p) (fromMaybe "" $ detail p)
  | Just x <- personality p = PTraitKey x
  | Just x <- reputation p = ReputationKey x (fromMaybe "" $ detail p)
  | Just x <- vf p = VFKey x (fromMaybe "" $ detail p)
  | Just x <- confidence p = ConfidenceKey x
  | Just x <- other p = OtherTraitKey x
  | Just x <- possession p = PossessionKey x
  | Just x <- lab p = EstateKey x
  | Just x <- combat p = CombatKey x
  | otherwise = NoTrait

-- | Is the trait a spell?
isSpell :: TraitKey -> Bool
isSpell (SpellKey _ _ _) = True
isSpell  _  = False
-- | Is the trait a virtue or flaw?
isVF :: TraitKey -> Bool
isVF (VFKey _ _) = True
isVF  _  = False


-- | Lists of all the arts in game
arts :: [ String ]
arts = [ "Creo", "Intellego", "Muto", "Perdo", "Rego", "Animàl", "Aquam", "Auram", "Corpus", "Herbam", "Ignem", "Imaginem", "Mentem", "Terram", "Vim" ]


-- | Get the full name of an art from the canonical two-letter abreviation.
artLongName :: String -> String
artLongName st = fromMaybe "" $ find ( (st'==) . take 2 ) arts
    where st' = take 2 st

-- | Convert the TeFo string to Form/Technique for sorting
fote :: String -> String
fote tf = drop 2 tf ++ take 2 tf

-- | Get the spell name from a TraitKey object
spellKeyName :: TraitKey -> String
spellKeyName ( SpellKey _ _ n ) = n
spellKeyName _ = "Error!"


-- | Construct a `TraitKey` for an art.
-- Only the two-letter abreviation is used in the key.
artKey :: String -> TraitKey
artKey = ArtKey . take 2
