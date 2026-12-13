{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Types.Advancement
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  The Advancement types representing Character improvement.
--
-- This module is a facade for the advancement type family; the
-- constituent modules define `ProtoTrait` (the trait change format),
-- `TraitAdvance` (applying trait changes), `Validation` (the report
-- type), and `CovAdvancement` (covenant advancement), and are
-- re-exported here.
--
-- Advancement is tricky because there are many different modes of study
-- and many special cases.  The basic structure uses two main types:
-- + Advancement is the changes defined by the user. 
-- + Augmented Advancement comprises the `Advancement` object and additional
--   inferred changes.
--
-- The Source Quality (SQ) is controled by several fields.
-- + Augmented Advancement `baseSQ` is the base source quality inferred
--   from other traits and general rules.
-- + Advancement `sourceQuality` allows the user to enter the basic
--   SQ manually.  This is required for Practice, and may be used to 
--   override the `baseSQ`.  If it differs from `baseSQ`, a warning
--   is issued.
-- + Augmented Advancement `bonusSQ` includes modifications derived
--   automatically from virtues and flaws, and other individual
--   circumstances.
-- + Advancement `bonusQuality` should be used for individual modifications
--   that cannot be automatically inferred, such as correspondent and Study
--   Bonus.
--
-- Also not the `scoreCap` or `sourceCap` that caps the score that can
-- be acquired from the source. This applies to books, trainers, and teachers.
--
-- The `Advancement` object has a list of `changes` which is `ProtoTrait`
-- objects modifying existing traits.  Similarly, `Augmented Advancement`
-- has `inferredTraits` for additional implied changes.
--
-----------------------------------------------------------------------------
module ArM.Types.Advancement ( Advancement(..) 
                             , defaultAdvancement
                             , Augmented(..) 
                             , noAdvT
                             , noAdv
                             , ContractAdvancement(..)
                             , AdvancementLike(..) 
                             , AdvancementType(..)
                             , ExposureType(..)
                             , BonusSQ(..)
                             , addChange
                             -- * Covenant Advancement
                             , CovAdvancement(..)
                             , noCovAdvancement
                             , GenAdvancement(..)
                             -- * Validation
                             , Validation(..) 
                             , addValidation
                             -- * ProtoTrait
                             , ProtoTrait(..)
                             , TraitKey(..)
                             , advanceTraitList
                             , defaultPT
                             , processChar
                             , regularXP
                             , getVF
                             ) where

import ArM.Helper
import ArM.Types.Advancement.CovAdvancement
import ArM.Types.Advancement.ProtoTrait
import ArM.Types.Advancement.TraitAdvance
import ArM.Types.Advancement.Validation
import ArM.Story
import ArM.Trait
import ArM.GameRules

import Data.Char
import Data.Aeson 
import Data.Aeson.Extra
import GHC.Generics
import Data.Text.Lazy                            ( fromStrict, unpack )
import Control.Monad

-- import ArM.Debug.Trace

-- * Advancement

-- ** Advancement Types

-- |
-- Main advancement modes as defined in the core rules [ArM]
data AdvancementType = Practice  | Adventure | Taught
                     | Trained | Reading | VisStudy
                     | Exposure ExposureType
                     | CharGen String
   deriving (Ord,Eq)

-- |
-- Different activities that grant Exposure but may require different
-- processing in advancement and validation.
data ExposureType = LabWork | Teaching | Training
                  | Writing | Copying | Authoring
                  | Initiation | OpeningArts | Work
                  | SpellInstruction
                  | OtherExposure String
   deriving (Show,Ord,Eq)

instance Show AdvancementType where
   show Practice   = "Practice"
   show Adventure  = "Adventure"
   show Taught = "Taught"
   show Trained  = "Trained"
   show Reading  = "Reading"
   show VisStudy = "Vis Study"
   show (Exposure (OtherExposure x)) = show x ++ " (Other Exposure)"
   show (Exposure x) = show x ++ " (Exposure)"
   show (CharGen x) = x 


instance ToJSON AdvancementType where
   -- exposures are written with the exposure prefix, so that they
   -- parse back as exposures and not as their near homonym, e.g.
   -- Training is an exposure while Trained is a mode of study
   toJSON (Exposure (OtherExposure x)) = toJSON ("Exposure: " ++ x)
   toJSON (Exposure x) = toJSON ("Exposure: " ++ show x)
   toJSON x = toJSON (show x)
instance FromJSON AdvancementType where
    parseJSON (String t) = pure $ parseAT (unpack (fromStrict t))
    parseJSON _ = mzero

-- |
-- Parse an ExposureType from a String, auxiliary for `FromJSON`
parseET :: String -> ExposureType
parseET x' = f $  trim x
  where f y | take 3 y == "lab" = LabWork
            | take 3 y == "tea" = Teaching
            | take 3 y == "tra" = Training
            | take 3 y == "wri" = Authoring
            | take 3 y == "aut" = Authoring
            | take 3 y == "cop" = Copying
            | take 3 y == "ini" = Initiation
            | take 3 y == "ope" = OpeningArts
            | take 3 y == "spe" = SpellInstruction
            | take 3 y == "wor" = Work
            | take 3 y == "oth" = OtherExposure $ dropWord $ trim x'
            | otherwise = OtherExposure x'
        x = map toLower x'

-- |
-- Parse an AdvancementType from a String, auxiliary for `FromJSON`
parseAT :: String -> AdvancementType
parseAT x' = f $ trim x
  where f y | take 3 y == "pra" = Practice
            | take 3 y == "adv" = Adventure
            | take 3 y == "tau" = Taught
            | take 3 y == "tra" = Trained
            | take 3 y == "rea" = Reading
            | take 3 y == "vis" = VisStudy
            | take 7 y == "chargen" = CharGen $ dropWord $ trim x'
            | take 3 y == "exp" = Exposure $ parseET $ dropWord $ trim x'
            | g (ex y) = Exposure (ex x')
            | otherwise = CharGen x'
        ex y = parseET y
        g (OtherExposure _) = False
        g _ = True
        x = map toLower x'

-- |
-- Drop the first word from a string.  
dropWord :: String -> String
dropWord "" = ""
dropWord (x:xs) | isSpace x = trim xs
                | otherwise = dropWord xs

-- ** The Advancement Type 

-- | The advancement object has two roles.
-- It can hold the advancemet from one season or chargen stage,
-- as specified by the user.
-- It can also hold additional field inferred by virtues and flaws.
-- One may consider splitting these two functions into two types.
-- Note that standard SQ should be recorded as `advSQ`, while individual
-- variation may be recorded as `advBonus`.
data Advancement = Advancement
     { mode :: AdvancementType    -- ^ mode of study
     , advSeason :: SeasonTime    -- ^ season or development stage
     , years :: Int               -- ^ number of years advanced
     , advNarrative :: [ String ]    -- ^ narrative description of the activities
     , advComment :: [ String ]      -- ^ freeform description of the activities
     , requires :: [ HarmKey ]    -- ^ possessions required for exclusive use
     , readsBook :: [ HarmKey ]      -- ^ Books used exclusively by the character
     , bookRead :: Maybe Book        -- ^ Books used exclusively by the character
     , sourceQuality :: Maybe XPType -- ^ Source Quality (SQ)
     , sourceCap :: Maybe Int        -- ^ Source Quality (SQ)
     , bonusSQ :: [ BonusSQ ]     -- ^ Bonus to Source Quality (SQ)
     , changes :: [ ProtoTrait ]  -- ^ trait changes defined by player
     , spellLevels :: Maybe Int   -- ^ spell level allowance
     , teacher :: Maybe HarmKey   -- ^ the teacher, for Taught advancements
     , teacherSQ :: Maybe XPType  -- ^ The SQ generated as teacher
     , copies :: Maybe HarmKey    -- ^ the book copied, if any
     , writes :: Maybe Book       -- ^ the book written, if any
     , keep :: Maybe Bool         -- ^ keep a book created by copying or
                                  -- writing with the author, instead of
                                  -- delivering it to the covenant library
     }
   deriving (Eq,Generic,Show)


-- | Default object for standardised initialisation of fields.
defaultAdvancement :: Advancement
defaultAdvancement = Advancement
     { mode = Exposure (OtherExposure "Undefined")
     , advSeason = NoTime
     , years = 0
     , advNarrative = []
     , advComment = []
     , requires = []
     , readsBook = []
     , bookRead = Nothing
     , sourceQuality = Nothing
     , sourceCap = Nothing
     , bonusSQ = []
     , changes = []
     , spellLevels = Nothing
     , teacher = Nothing
     , teacherSQ = Nothing
     , copies = Nothing
     , writes = Nothing
     , keep = Nothing
     }


instance ToJSON Advancement where
    toJSON a = objectOmitting $
        [ pairIf (mode a /= CharGen "Nothing") "mode" (mode a)
        , pairIf (advSeason a /= NoTime) "season" (advSeason a)
        , pairIf (years a /= 0) "years" (years a)
        , pairIf (not (null (advNarrative a))) "narrative" (advNarrative a)
        , pairIf (not (null (advComment a))) "comment" (advComment a)
        , pairIf (not (null (requires a))) "requires" (requires a)
        , pairIf (not (null (readsBook a))) "reads" (readsBook a)
        , Just ("book" .= bookRead a)
        , Just ("sourceQuality" .= sourceQuality a)
        , Just ("sourceCap" .= sourceCap a)
        , pairIf (not (null (bonusSQ a))) "bonusQuality" (bonusSQ a)
        , pairIf (not (null (changes a))) "changes" (changes a)
        , Just ("spellLevels" .= spellLevels a)
        , Just ("teacher" .= teacher a)
        , Just ("teacherSQ" .= teacherSQ a)
        , Just ("copies" .= copies a)
        , Just ("writes" .= writes a)
        , Just ("keep" .= keep a)
        ]

instance FromJSON Advancement where
    parseJSON = withObject "Advancement" $ \v -> Advancement
        <$> v .:? "mode" .!= CharGen "Nothing"
        <*> fmap parseSeasonTime ( v .:? "season" )
        <*> v .:? "years" .!= 0
        <*> v `parseCollapsedList` "narrative" 
        <*> v `parseCollapsedList` "comment" 
        <*> v `parseCollapsedList` "requires"
        <*> v `parseCollapsedList` "reads"
        <*> v .:? "book"
        <*> v .:? "sourceQuality"
        <*> v .:? "sourceCap"
        <*> v `parseCollapsedList` "bonusQuality"
        <*> v `parseCollapsedList` "changes"
        <*> v .:? "spellLevels"
        <*> v .:? "teacher"
        <*> v .:? "teacherSQ"
        <*> v .:? "copies"
        <*> v .:? "writes"
        <*> v .:? "keep"

instance Timed Advancement where
     season  = advSeason
instance StoryObject Advancement where
     name a = showTime (strSQ a) (season a) (mode a) (years a)
     narrative  = advNarrative
     comment  = advComment
     addNarrative s x = x { advNarrative = s:narrative x }
     addComment s x = x { advComment = s:comment x }

-- | Render the season and mode of an advancement
showTime :: String -> SeasonTime -> AdvancementType -> Int -> String
showTime xps NoTime tp y = (show tp ++ xps ++ showYears y)
showTime xps x tp y = (show x ++ xps ++ showYears y ++ " " ++ show tp)

-- | Render the duration of an advancement
showYears :: Int -> String
showYears 0 = ""
showYears x = " (" ++ show x ++ " years)"

-- | A Bonus with a description
data BonusSQ = BonusSQ 
         { sourceBonus :: XPType
         , bonusSource :: String
         }
         deriving (Eq,Generic,Show)
instance ToJSON BonusSQ
instance FromJSON BonusSQ



-- ** The AdvancementLike Class
class GenAdvancement a => ContractAdvancement a where
    -- | Merge explicit and inferred advancement into one object
    contractAdvancement :: Augmented a -> a
    -- | The empty advancement of the given season, used where the
    -- design or the plan has no entry for the season
    noAdvancement :: SeasonTime -> a

instance ContractAdvancement Advancement where
    contractAdvancement ad = Advancement 
          { mode = ( mode . explicitAdv ) ad
          , advSeason = season ad
          , years = ( fmlmax years ) ad
          , advNarrative = ( fmls narrative ) ad
          , advComment = ( fmls comment ) ad
          , requires = ( fmls requires ) ad
          , readsBook = ( fmls readsBook ) ad
          , bookRead = ( fmlx bookRead ) ad
          , sourceQuality =  ( fmlx sourceQuality ) ad
          , sourceCap  = ( fmlx sourceCap ) ad
          , bonusSQ = ( fmls bonusSQ ) ad
          , changes = ( fmls changes ) ad
          , spellLevels = ( fmlx spellLevels ) ad
          , teacher = ( fmlx teacher ) ad
          , teacherSQ = ( fmlx teacherSQ ) ad
          , copies = ( fmlx copies ) ad
          , writes = ( fmlx writes ) ad
          , keep = ( fmlx keep ) ad
          }
    noAdvancement t = defaultAdvancement { advSeason = t }

-- |
-- The AdvancementLike class gives a common API to Advancement and
-- Augmented Advanceemnt
class (Timed a,StoryObject a) => AdvancementLike a where
     -- | The type of advancement
     advMode :: a -> AdvancementType
     -- | Source Quality
     advSQ :: a -> Maybe XPType
     -- | Does the advancement give Exposure XP only?
     isExposure :: a -> Bool
     isExposure = f . advMode
        where f (Exposure _) = True
              f _ = False
     totalBonusSQ :: a -> XPType
     effectiveSQ :: a -> Maybe XPType
     -- | Sort the list of trait changes 
     sortAdvTraits :: a -> a
     -- | Count regular XP (excluding reputation) spent in an Advancement
     spentXP :: a -> XPType
     -- | Count spell levels from an Advancement
     spentLevels :: a -> Int

instance AdvancementLike Advancement where
     advMode = mode
     advSQ = sourceQuality
     totalBonusSQ = sum . map sourceBonus . bonusSQ
     effectiveSQ a = fmap (+(totalBonusSQ a)) $ sourceQuality a 
     spentXP = sum . map regularXP . changes
     spentLevels = sum . map ( lvls . protoTrait ) . changes
         where lvls (SpellKey _ x _) = x
               lvls _ = 0
     sortAdvTraits x = x { changes = sortTraits $ changes x }

instance (Timed a, AdvancementLike a,ContractAdvancement a) 
       => AdvancementLike (Augmented a) where
     advMode = advMode . contractAdvancement
     advSQ = advSQ . contractAdvancement
     isExposure = isExposure . contractAdvancement
     totalBonusSQ = totalBonusSQ . contractAdvancement 
     effectiveSQ = effectiveSQ . contractAdvancement
     spentXP = spentXP . explicitAdv
     spentLevels = spentLevels . explicitAdv
     sortAdvTraits x = x { explicitAdv = sortAdvTraits $ explicitAdv x
                         , inferredAdv = sortAdvTraits $ inferredAdv x }


-- ** The Augmented Advancement

-- | Advancement with additional inferred information.
data Augmented a = Adv
     { explicitAdv :: a    -- ^ Explictly recorded (original) advancement
     , inferredAdv :: a    -- ^ Inferred advancement data
     , validation :: [Validation] -- ^ Report from validation
     }
   deriving (Eq,Show,Generic)

addValidation :: [Validation] -> Augmented a -> Augmented a
addValidation vs a = a { validation = vs ++ validation a }

-- | An empty augmented advancement for the given season, used
-- where the design or the plan has no entry for the season.  The
-- explicit advancement carries the season;  the inferred one is
-- the empty advancement proper.
noAdvT :: ContractAdvancement a => SeasonTime -> Augmented a
noAdvT t = Adv (noAdvancement t) (noAdvancement NoTime) []

-- | An empty augmented advancement of no season in particular
noAdv :: ContractAdvancement a => Augmented a
noAdv = noAdvT NoTime

instance ToJSON a => ToJSON (Augmented a) where
    toEncoding = genericToEncoding defaultOptions
instance FromJSON a => FromJSON (Augmented a) where
    parseJSON = withObject "AugmentedAdvancement" $ \v -> Adv
        <$> v .: "explicitAdv"
        <*> v .: "inferredAdv"
        <*> v .: "validation"

instance Timed a => Timed (Augmented a) where
     season  = season . explicitAdv 

instance (Timed a, ContractAdvancement a, AdvancementLike a, StoryObject a) 
      => StoryObject (Augmented a) where
    name = name . contractAdvancement
    narrative  = narrative . contractAdvancement
    comment  = comment . contractAdvancement
    addNarrative s a = a { inferredAdv = addNarrative s $ inferredAdv a }
    addComment s a = a { inferredAdv = addComment s $ inferredAdv a }

-- | Summarise SQ for display purposes
strSQ :: (AdvancementLike a) => a -> String
strSQ a = showSQ (advSQ a) (totalBonusSQ a)

-- | Render the source quality of an advancement
showSQ :: Maybe XPType -> XPType -> String
showSQ Nothing 0 = ""
showSQ (Just x) 0 = " (" ++ showNum x ++ "xp)"
showSQ Nothing (x) = " (" ++ showNum x ++ "xp)"
showSQ (Just x) (y) = " (" ++ showNum x ++ f y ++ "xp)"
    where f 0 = ""
          f z = "+" ++ showNum z

-- | Merge a list field of the explicit and the inferred
-- advancement.  The changes written by the player come first, and
-- the inferred changes are appended after them.
fmls :: (a -> [b]) -> Augmented a -> [b]
fmls f a = f (explicitAdv a) ++ f (inferredAdv a)

-- | Merge an optional field of the explicit and the inferred
-- advancement.  The value given by the player takes precedence;
-- the inferred value is used only when the player gave none.
fmlx :: Show b => (a -> Maybe b) -> Augmented a -> Maybe b
fmlx f aa = exa `mplus` inf
   where exa =  f (explicitAdv aa)
         inf =  f (inferredAdv aa)
fmlmax :: (a -> Int) -> Augmented a -> Int
fmlmax f aa = inf `max` exa
   where exa =  f (explicitAdv aa)
         inf =  f (inferredAdv aa)

-- * Covenant Advancement 
--
-- The `CovAdvancement` type is defined in
-- "ArM.Types.Advancement.CovAdvancement"; its class instances are
-- here, next to the corresponding instances for `Advancement`.

instance ContractAdvancement CovAdvancement where
  contractAdvancement aug = CovAdvancement
     { caSeason = season aug
     , caStory = fmls caStory aug
     , caChanges = fmls caChanges aug
     , newTraits = fmls newTraits aug
     , bhChanges = fmls bhChanges aug
     , joining = fmls joining aug
     , leaving = fmls leaving aug
     , bookFile = fmlx bookFile aug
     , acquired = fmls acquired aug
     , lost = fmls lost aug
     , newLabs = fmls newLabs aug
     , caType = caType (explicitAdv aug)
     }
  noAdvancement t = noCovAdvancement { caSeason = t }

class (Timed a) => GenAdvancement a where
    advancementmode :: a -> String
instance GenAdvancement Advancement where
    advancementmode = show . mode
instance GenAdvancement CovAdvancement where
    advancementmode = caType
instance (GenAdvancement a,ContractAdvancement a)
        => GenAdvancement (Augmented a) where
    advancementmode = advancementmode . contractAdvancement

addChange :: ProtoTrait  -- ^ ProtoTrait to add
             -> Augmented Advancement -- ^ Advancement 
             -> Augmented Advancement -- ^ modified Advancement
addChange pt ad = ad { explicitAdv = ad' { changes = pt:changes ad' } }
    where ad' = explicitAdv ad
