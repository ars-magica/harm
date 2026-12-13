{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Types.Advancement.ProtoTrait
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
-- 
-- Description :  The `ProtoTrait` type representing trait changes.
--
-- Traits are represented as `ProtoTrait` objects in the design and
-- advancement. A `ProtoTrait` can represent either a new trait or a
-- change to an existing trait.
--
-- Processing advancements, the `ProtoTrait` is converted to a `Trait` 
-- object, representing the current state of the trait.
--
-- There are individual types for each kind of trait, e.g. virtue/flaw,
-- ability, spell, art, etc.   Conversion between a `Trait` object and
-- a more specific type, like `Art`, is done by the (polymorphic)
-- `toTrait` and `getTrait` functions.
--
-- Applying a list of prototraits `ps` to a list of traits `ts` is
-- done in "ArM.Types.Advancement.TraitAdvance", by `advanceTraitList`.
--
-----------------------------------------------------------------------------
module ArM.Types.Advancement.ProtoTrait ( ProtoTrait(..)
                      , TraitKey(..)
                      , defaultPT
                      , updateOther
                      , regularXP
                      , getVF
                      ) where

import ArM.GameRules
import ArM.Helper
-- import ArM.Trait
import ArM.Trait
import ArM.Story

import GHC.Generics
import Data.Aeson
import Data.Aeson.Types
import Data.Aeson.Extra
import qualified Data.Aeson.KeyMap as KM
import Data.Maybe 
import Control.Monad

import ArM.Debug.Trace

-- | 
-- * ProtoTrait

-- | A `ProtoTrait` represents a new trait or an advancement of an existing trait
-- as represented in the JSON input.  
-- Most fields are used only for certain types of traits and are Nothing for other
-- types.  This is the case, in particular, for the first quite a few fields which
-- give the name of the trait of the relevant type only. 
data ProtoTrait = ProtoTrait
    { protoTrait :: TraitKey
    , aging :: Maybe Aging        -- ^ Aging object 
    , possession :: Maybe Possession 
                 -- ^ Possesion includes weapon, vis, equipment, etc.
    , gives :: Maybe HarmKey
                 -- ^ the recipient of the possession, another character
                 -- or covenant, to which it is given away
    , lab :: Maybe Lab            
                 -- ^ A Magus' laboratory
    , combat :: Maybe CombatOption 
                 -- ^ Possesion includes weapon, vis, equipment, etc.
    , spec :: Maybe String        -- ^ specialisation of an ability
    , levelCap :: Maybe Int       -- ^ cap on advancement
    , spellRecord :: Maybe SpellRecord
                 -- ^ Spell if the trait is a spell
    , mastery :: Maybe [ String ]   -- ^ mastery options for a spell
    , flawless :: Maybe Bool   -- ^ for a spell, if flawless magic applies
    , score :: Maybe Int       -- ^ new score to replace the old one
    , bonusScore :: Maybe Int  
                 -- ^ bonus from puissant; should also be used on initial 
                 -- characteristics for the bonus from Strong Faerie Blood
                 -- or Great/Poor Characteristic to keep it separate from
                 -- the levels bought from points.
    , multiplyXP :: Maybe Float  -- ^ XP multiplier from affinities and similar
    , cost :: Maybe Int          -- ^ cost of a virtue or flaw
    , points :: Maybe Int        -- ^ points for confidence/true faith/etc (additive)
    , xp :: Maybe XPType         -- ^ XP allocated to the trait
    , bonusXP :: Maybe XPType    -- ^ bonus XP not subject to affinity
    , agingPts :: Maybe Int      -- ^ aging points for characteristicds (additive)
    , charBonuses :: [(Int,Int)] -- ^ bonuses from virtues to apply to a characteristic
    , multiplicity :: Maybe Int  -- ^ number of types a virtue/flaw is taken;
                                 -- could be negative to remove an existing, but
                                 -- this is not yet implemented
    , ptComment :: [ String ]  -- ^ freeform comment
    , ptNarrative :: [ String ]  -- ^ freeform narrative
    } deriving (Eq,Generic)

-- | Default ProtoTrait object, used internally for step-by-step construction of
-- new objects.
defaultPT :: ProtoTrait
defaultPT = ProtoTrait { protoTrait = NoTrait
                             , aging = Nothing
                             , possession = Nothing
                             , gives = Nothing
                             , lab = Nothing
                             , combat = Nothing
                             , spec = Nothing
                             , levelCap = Nothing
                             , spellRecord = Nothing
                             , mastery = Nothing
                             , flawless = Nothing
                             , score = Nothing
                             , bonusScore = Nothing
                             , multiplyXP = Nothing
                             , cost = Nothing
                             , points = Nothing
                             , xp = Nothing
                             , bonusXP = Nothing
                             , agingPts = Nothing
                             , charBonuses = []
                             , multiplicity = Nothing
                             , ptComment = []
                             , ptNarrative = []
                             }

-- | Parse an ability key from a JSON object
parseAbilityKey :: Object -> Parser TraitKey
parseAbilityKey v = AbilityKey <$> v .:  "ability"
-- | Parse an art key from a JSON object
parseArtKey :: Object -> Parser TraitKey
parseArtKey v = artKey <$> v .:  "art"
-- | Parse a virtue key from a JSON object
parseVirtueKey :: Object -> Parser TraitKey
parseVirtueKey v = VFKey <$> v .:  "virtue" <*> v .:? "detail" .!= ""
-- | Parse a flaw key from a JSON object
parseFlawKey :: Object -> Parser TraitKey
parseFlawKey v = VFKey <$> v .:  "flaw" <*> v .:? "detail" .!= ""
-- | Parse a characteristic key from a JSON object
parseCharKey :: Object -> Parser TraitKey
parseCharKey v = CharacteristicKey <$> v .: "characteristic" 
-- | Parse a personality trait key from a JSON object
parsePTraitKey :: Object -> Parser TraitKey
parsePTraitKey v = PTraitKey <$> v .: "ptrait" 
-- | Parse a confidence (like) key from a JSON object
parseConfidenceKey :: Object -> Parser TraitKey
parseConfidenceKey v = ConfidenceKey <$> v .: "confidence" 
-- | Parse an OtherTrait key from a JSON object
parseOtherTraitKey :: Object -> Parser TraitKey
parseOtherTraitKey v = OtherTraitKey <$> v .: "other" 
-- | Parse a Reputation key from a JSON object
parseReputationKey :: Object -> Parser TraitKey
parseReputationKey v = ReputationKey <$> v .: "reputation"  <*> v .:? "locale" .!= "--"
-- | Parse a Spell key from a JSON object
parseSpellKey :: Object -> Parser TraitKey
parseSpellKey v = SpellKey <$> fmap fote (v .:? "tefo" .!= "TeFo")
                           <*> v .:? "level" .!= 0
                           <*> v .: "spell"  

-- | Parse a TraitKey from a JSON object.
-- Not all trait types are supported.  This is used only as an auxiliary for 
-- parsing ProtoTrait objects.
parseKey :: Object -> Parser TraitKey
parseKey v = foldr mplus (pure NoTrait)
          [ (parseArtKey v), (parseAbilityKey v), (parseVirtueKey v), (parseFlawKey v)
          , (parsePTraitKey v), (parseCharKey v), (parseConfidenceKey v) 
          , (parseReputationKey v), (parseSpellKey v), (parseOtherTraitKey v) ]

instance ToJSON ProtoTrait where
    toJSON p = objectOmitting $ keyPairs ++
        [ Just ("aging" .= aging p)
        , Just ("possession" .= possession p)
        , Just ("gives" .= gives p)
        , Just ("lab" .= lab p)
        , Just ("combat" .= combat p)
        , Just ("spec" .= spec p)
        , Just ("levelCap" .= levelCap p)
        , Just ("spellRecord" .= spellRecord p)
        , Just ("mastery" .= mastery p)
        , Just ("flawless" .= flawless p)
        , Just ("score" .= score p)
        , Just ("bonusScore" .= bonusScore p)
        , Just ("multiplyXP" .= multiplyXP p)
        , Just ("cost" .= cost p)
        , Just ("points" .= points p)
        , Just ("xp" .= xp p)
        , Just ("bonusXP" .= bonusXP p)
        , Just ("agingPts" .= agingPts p)
        , pairIf (not (null (charBonuses p))) "charBonus" (charBonuses p)
        , Just ("multiplicity" .= multiplicity p)
        , pairIf (not (null (ptComment p))) "comment" (ptComment p)
        , pairIf (not (null (ptNarrative p))) "narrative" (ptNarrative p)
        ]
      where -- the trait key is written inline in the same object,
            -- as in the input files, e.g. @art: Creo, xp: 24@
            keyPairs = case toJSON (protoTrait p) of
                Object o -> map Just (KM.toList o)
                _ -> []
instance FromJSON ProtoTrait where
    parseJSON = withObject "ProtoTrait" $ \v -> ProtoTrait
        <$> parseKey v
        <*> v .:?  "aging"
        <*> v .:?  "possession"
        <*> v .:?  "gives"
        <*> v .:?  "lab"
        <*> v .:?  "combat"
        <*> v .:?  "spec"
        <*> v .:?  "levelCap"
        <*> v .:?  "spellRecord"
        <*> v .:?  "mastery"
        <*> v .:?  "flawless"
        <*> v .:?  "score"
        <*> v .:?  "bonusScore"
        <*> v .:?  "multiplyXP"
        <*> v .:?  "cost"
        <*> v .:?  "points"
        <*> v .:?  "xp"
        <*> v .:?  "bonusXP"
        <*> v .:?  "agingPts"
        <*> v .:?  "charBonus"  .!= []
        <*> v .:?  "multiplicity"
        <*> v `parseCollapsedList`  "comment" 
        <*> v `parseCollapsedList`  "narrative" 

showBonusScore :: ProtoTrait -> String
showBonusScore pt | Just v <- bonusScore pt = " Bonus " ++ showSigned v
                  | otherwise = ""
showMult :: ProtoTrait -> String
showMult pt | Just v <- multiplyXP pt = " x" ++ show v ++ "xp"
            | otherwise = ""
showFlawless :: ProtoTrait -> String
showFlawless pt | Just True == flawless pt = " with flawless magic"
                | otherwise = ""
showSpec :: ProtoTrait -> String
showSpec pt | Just s <- spec pt = " [" ++ s ++ "]"
            | otherwise = ""
showXP :: ProtoTrait -> String
showXP p = " " ++ showNum ( fromMaybe 0 (xp p) ) ++ "xp" ++ f (bonusXP p)
    where f Nothing = ""
          f (Just x) = " + " ++ showNum x ++ " bonus xp"

showMastery :: Maybe [String] -> String
showMastery Nothing = ""
showMastery (Just []) = ""
showMastery (Just (x:xs)) = ' ':(foldl (++) x $ map (", "++) xs)

instance StoryObject ProtoTrait where
   name = show . traitKey
   comment = ptComment
   narrative = ptNarrative
instance Show ProtoTrait  where
   show p = showPT k p ++ cms (ptComment p)
      where cms [] = ""
            cms xs = " (" ++ (foldr (++) "" xs) ++ ")"
            k = protoTrait p

-- | Auxiliary for show
showPT :: TraitKey -> ProtoTrait -> String
showPT (AbilityKey x) p =
           "Ability: " ++ x  ++ showSpec p
           ++ showXP p
           ++ showBonusScore p ++ "; " ++ showMult p
showPT art@(ArtKey _) p =
           "Art: " ++ show art ++ showXP p
           ++ showBonusScore p ++ "; " ++ showMult p
showPT (VFKey vfn d) p =
              "Virtue/Flaw: " ++ vfn ++ ds ++ " ("
              ++ show ( fromMaybe 0 (cost p) ) 
              ++ mul (multiplicity p)
              ++ ")"
        where ds | d == "" = d
                 | otherwise = ':':' ':d
              mul Nothing = ""
              mul (Just x) = " x" ++ show x
showPT (CharacteristicKey cn) p = "Characteristic: " ++ cn  ++
           " " ++ show ( fromMaybe 0 (score p) ) ++ showAging p 
showPT (PTraitKey cn) p = "Personality Trait: " ++ cn
                     ++ " " ++ maybeShow (score p)
showPT (ConfidenceKey cn) p = 
              cn ++ ": " ++ show (fromMaybe 0 (score p)) ++ " (" ++
              show ( fromMaybe 0 (points p) ) ++ ")"
showPT (OtherTraitKey cn) p = cn ++ " " ++ show ( fromMaybe 0 ( points p ) )
showPT (ReputationKey cn lc) p = "Reputation: " ++ cn ++
              " [" ++ lc ++ "]" ++ showXP p
showPT k@(SpellKey _ _ _) p = "Spell: " ++ show k ++ showXP p
                    ++ showMastery (mastery p) ++ showMult p
                    ++ showFlawless p
showPT _ p
       | Just x <- possession p, Just k <- gives p
         = "Gives " ++ name x ++ " to " ++ show k
showPT _ p 
       | Just x <- possession p = "Possession: " ++ show x
       | Just x <- lab p = "Lab: " ++ show (name x)
       | Just x <- combat p = show x
       | Just x <- aging p = show x
       | otherwise  = ttrace $ "No Trait for this ProtoTrait (showPT) " ++ (show $ protoTrait p)


instance Ord ProtoTrait where
     compare x y = compare (traitKey x) (traitKey y)

showAging :: ProtoTrait -> String
showAging p | Nothing == agingPts p = ""
            | otherwise = " (" ++ (ishow $ agingPts p) ++ " aging points)"
    where ishow Nothing = "-"
          ishow (Just x) = show x

instance TraitClass ProtoTrait where
   traitKey p
       | NoTrait /= (protoTrait p) = protoTrait p
       | Just x <- possession p = traitKey x
       | Just x <- lab p = traitKey x
       | Just x <- combat p = traitKey x
       | Just _ <- aging p = AgeKey
       | otherwise  = error ("No Trait for this ProtoTrait (traitKey): "
                              ++ show p)

   toTrait p = fromMaybe (error "No Trait for this ProtoTrait (toTrait)")
              $ computeTraitAll p
   getTrait _ = Nothing

-- | List of tentative functions converting ProtoTrait to Trait.
computeList :: [ ProtoTrait -> Maybe Trait ]
computeList = [ computeTrait 
              , fmap CombatOptionTrait . combat
              , fmap EstateTrait . lab
              , fmap PossessionTrait . possession
              , fmap (AgeTrait . toAge . ttrace ) . aging
              ]

-- | Compute the `Trait` defined by a ProtoTrait, if any.  The result
-- is Nothing if the ProtoTrait has neither a key nor one of the
-- trait objects; the function is total.
computeTraitAll :: ProtoTrait -> Maybe Trait
computeTraitAll p = foldr mplus Nothing [ f p | f <- computeList ]

-- | Compute Trait from ProtoTrait if possible, based on the key.
-- Fallback keys derived from the trait objects the ProtoTrait
-- carries need not be considered here, as the corresponding
-- `computeList` entries handle those ProtoTraits.
computeTrait :: ProtoTrait   -> Maybe Trait  
computeTrait p = computeTrait' (protoTrait p) p

-- | Compute Trait from ProtoTrait if possible.
computeTrait' :: TraitKey     -- ^ The trait's key
              -> ProtoTrait   -- ^ The ProtoTrait 
              -> Maybe Trait  -- ^ Resulting Trait
computeTrait' NoTrait _ = Nothing
computeTrait' (AbilityKey nm) p = Just $ AbilityTrait $
           Ability { abilityName = nm
                , speciality = spec p
                , abilityXP = x
                , abilityScore = s
                , abilityExcessXP = y
                , abilityBonus = fromMaybe 0 $ bonusScore p
                , abilityMultiplier = fromMaybe 1.0 $ multiplyXP p
                , abilityNarrative = ptNarrative p
                , abilityComment =  ptComment p
                }
      where (s,y) = getAbilityScore (Just x)
            x = fromMaybe 0 (xp p) + fromMaybe 0 (bonusXP p)
computeTrait' vf@(VFKey _ _) p = fmap VFTrait $ computeVF vf p
computeTrait' (CharacteristicKey x) p = Just $ CharacteristicTrait $ Characteristic
                { characteristicName = x
                , charScore = fromMaybe 0 (score p) + fromMaybe 0 (bonusScore p)
                , agingPoints = fromMaybe 0 (agingPts p)
                , charBonusList = charBonuses p }
computeTrait' (ArtKey nam) p = Just $ ArtTrait $
                Art { artName = artLongName nam
                    , artXP = x
                    , artScore = s
                    , artExcessXP = y
                    , artBonus = fromMaybe 0 $ bonusScore p
                    , artMultiplier = fromMaybe 1.0 $ multiplyXP p
                    }
     where   y = x - pyramidScore s
             s = scoreFromXP x
             x = fromMaybe 0 (xp p) + fromMaybe 0 (bonusXP p)
computeTrait' (PTraitKey nam) p = Just $ PTraitTrait $ PTrait { ptraitName = nam
                           , pscore = fromMaybe 0 (score p) }
computeTrait' (ConfidenceKey nam) p = Just $ ConfidenceTrait $ Confidence { cname = nam
                           , cscore = fromMaybe 0 (score p) 
                           , cpoints = fromMaybe 0 (points p)
                           }
computeTrait' (OtherTraitKey n) p = Just $ OtherTraitTrait
                $ updateOther xpts $ OtherTrait { trait = n
                             , otherScore = fromMaybe 0 (score p) 
                             , otherExcess = 0 }
         where xpts = fromMaybe 0 (points p) 
computeTrait' (ReputationKey n l) p = Just $ ReputationTrait
           $ Reputation { reputationName = n
                      , repLocale = l
                      , repXP = fromMaybe 0 (xp p)
                      , repScore = s
                      , repExcessXP = y
                      }
      where (s,y) = getAbilityScore (xp p)
computeTrait' (SpellKey ft lv sn) p =  Just $ SpellTrait $ 
                Spell { spellName = sn
                      , spellLevel = lv
                      , spellTeFo = fote ft
                      , spellXP = x
                      , masteryScore = s
                      , masteryOptions = fromMaybe [] (mastery p)
                      , spellExcessXP = y
                      , spellMultiplier = m
                      , spellCastingScore = Nothing
                      , spellNarrative = ptNarrative p
                      , spellTComment = ptComment p
                      , spellTRecord = spellRecord p
                      }
         where  (s',y) = getAbilityScore (Just x)
                fless = fromMaybe False $ flawless p
                m | fless = 2
                  | otherwise = fromMaybe 1.0 $ multiplyXP p
                s | s' > 0 = s'
                  | fless = 1
                  | otherwise = 0
                x = fromMaybe 0 (xp p) + fromMaybe 0 (bonusXP p)
computeTrait' _ _ = Nothing

computeVF :: TraitKey -> ProtoTrait -> Maybe VF
computeVF (VFKey x d) p = Just $ VF
                    { vfname = x, vfcost = fromMaybe 0 (cost p), vfDetail = d
                    , vfAppliesTo = Nothing
                    , vfMultiplicity = fromMaybe 1 $ multiplicity p
                    , vfComment = ptComment p 
                    , vfNarrative = ptNarrative p
                    }
computeVF _ _ = Nothing

-- | Calculate the score and excess of an `OtherTrait` from points
-- invested, incrementally.  Used both to create a new trait
-- (`computeTrait'`) and to advance an existing one
-- (`advanceOtherTrait` in "ArM.Types.Advancement.TraitAdvance").
updateOther :: Int -> OtherTrait -> OtherTrait
updateOther x ab
    | x < tr = ab { otherExcess = x }
    | otherwise = updateOther (x-tr) 
                $ ab { otherScore = sc+1, otherExcess = 0 }
    where sc = otherScore ab
          tr = (sc+1)*5

-- * Convenience Functions

-- | Count regular XP (excluding reputation) from a ProtoTrait
regularXP :: ProtoTrait -> XPType
regularXP p = g (protoTrait p) 
     where g (AbilityKey _) = x
           g (ArtKey _) = x
           g (SpellKey _ _ _) = x
           g _ = 0
           x = fromMaybe 0 $ xp p

-- | Get the virtues and flaws from a list of ProtoTrait objects, and convert them to
-- VF objects
getVF :: [ ProtoTrait ] -> [ VF ]
getVF = filterNothing . map ( \ x -> computeVF (protoTrait x) x )
