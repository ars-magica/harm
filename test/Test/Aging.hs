{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Test.Aging
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Tests for aging, "ArM.Trait.Aging" and the aging
-- bookkeeping of the advancement rules.
--
-- The aging table is the core of the ArM5 aging rules, and the
-- tests cover every row of it.  The advancement of the `Age` trait
-- and the Decrepitude bookkeeping are also covered, as is the
-- YAML serialisation of the aging objects.  The full pipeline is
-- exercised by the golden file tests, using the aging data of the
-- demo saga.
--
-----------------------------------------------------------------------------
module Test.Aging ( agingTests ) where

import Test.QuickCheck
import qualified Data.Aeson as Aeson

import ArM.GameRules ( pyramidScore )
import ArM.Trait
import ArM.Types.Advancement.ProtoTrait ( updateOther )
import ArM.Character.Inference ( addInference )
import ArM.Story ( SeasonTime(..), Season(..), Story(..) )
import ArM.Types.Advancement
import ArM.Types.Harm ( Character(..), CharacterConcept(..)
                      , CharacterType(..) )
import Data.KeyPair ( KeyPairList(..) )
import Data.Maybe ( listToMaybe )

-- |
-- = Merging Explicit and Inferred Changes

-- | The changes written by the player come first, and the
-- inferred changes are appended after them;  for optional fields,
-- the value given by the player takes precedence over the
-- inferred one.
prop_explicitBeforeInferred :: Property
prop_explicitBeforeInferred = conjoin
    [ changes (contractAdvancement charAdv) === [ xpPT 1, xpPT 2 ]
    , sourceQuality (contractAdvancement charAdv') === Just 7
    , caStory (contractAdvancement covAdv) === [ covStory "A", covStory "B" ]
    ]
  where charAdv = Adv (defaultAdvancement { changes = [ xpPT 1 ] })
                      (defaultAdvancement { changes = [ xpPT 2 ] }) []
        charAdv' = Adv (defaultAdvancement { sourceQuality = Just 7 })
                       (defaultAdvancement { sourceQuality = Just 8 }) []
        covAdv = Adv (noCovAdvancement { caStory = [ covStory "A" ] })
                     (noCovAdvancement { caStory = [ covStory "B" ] }) []
        covStory t = Story NoTime t [] [] Nothing
        xpPT n = defaultPT { xp = Just n }

-- |
-- = The Aging Table

-- | Totals of 2 or less mean no apparent aging:  the apparent age
-- falls one year behind for every year gained.
prop_agingTable_noApparentAging :: Property
prop_agingTable_noApparentAging = forAll (choose (-10, 2)) $ \n ->
    agingTable n === AgingOutcome 1 [] False

-- | Totals of 3 to 12 have no effect beyond the passing of the
-- year.  For totals of 10 to 12, the characteristic taking the
-- aging point is chosen by the player, which is not a matter for
-- the table itself.
prop_agingTable_plainYears :: Property
prop_agingTable_plainYears = forAll (choose (3, 12)) $ \n ->
    agingTable n === noAgingOutcome

-- | Totals of 13 and of 22 or more are crises.
prop_agingTable_crisis :: Property
prop_agingTable_crisis = forAll (choose (13, 40)) $ \n ->
    agingCrisis (agingTable n) === (n == 13 || n >= 22)

-- | The middle rows of the table name the characteristics that
-- take one aging point each.
prop_agingTable_rows :: Bool
prop_agingTable_rows =
    and [ agingPointList (agingTable n) == [ (c,1) | c <- cs ]
        | (n, cs) <- agingRows ]
  where
    agingRows :: [ (Int, [ String ]) ]
    agingRows = [ (14, [ "Qik" ]), (15, [ "Sta" ]), (16, [ "Per" ])
                , (17, [ "Pre" ]), (18, [ "Str", "Sta" ])
                , (19, [ "Dex", "Qik" ]), (20, [ "Com", "Pre" ])
                , (21, [ "Int", "Per" ]) ]

-- | A summary of the table, for all totals of interest:  apparent
-- age falls behind exactly on 2 or less, and aging points are
-- given exactly on the rows from 14 to 21.
prop_agingTable_summary :: Property
prop_agingTable_summary = forAll (choose (-10, 40)) $ \n ->
    (agingApparent (agingTable n) === if n <= 2 then 1 else 0)
    .&&. ((not . null . agingPointList $ agingTable n)
              === (n >= 14 && n <= 21))

-- |
-- = The Age Trait

-- | Advancing the age adds the years of the aging object.
prop_advanceAge_years :: Property
prop_advanceAge_years = forAll (choose (0, 100)) $ \n ->
    ageYears (advanceAge defaultAging { addYears = n } age0) === 40 + n

-- | Advancing the age moves the apparent age one year behind for
-- every year of the aging object.
prop_advanceAge_apparent :: Property
prop_advanceAge_apparent = forAll (choose (0, 100)) $ \n ->
    apparentYounger (advanceAge defaultAging { deltaYounger = n } age0) === n

-- | A new Longevity Ritual score and a new aging bonus are entered
-- by the aging object.
prop_advanceAge_ritual :: Property
prop_advanceAge_ritual =
    (longevityRitual ag', agingRollBonus ag') === (3, 2)
  where ag' = advanceAge defaultAging { longevity = Just 3
                                       , agingBonus = Just 2 } age0

-- | A character of 40 years for the `Age` trait tests.
age0 :: Age
age0 = Age { ageYears = 40, apparentYounger = 0, ageLimit = 35
           , longevityRitual = 0, agingRollBonus = 0, ageComment = [] }

-- |
-- = Decrepitude

-- | Decrepitude increases as an Ability from the aging points
-- [ArM]:  a character with seventeen aging points has score 2.
prop_decrepitude17 :: Property
prop_decrepitude17 =
    updateOther 17 (OtherTrait "Decrepitude" 0 0)
        === OtherTrait "Decrepitude" 2 2

-- | Points added to a trait, be it Decrepitude or Warping, are
-- split into a score and a remainder as for an Ability.
prop_updateOther :: Property
prop_updateOther = forAll (choose (0, 10000)) $ \n ->
    let t = updateOther n (OtherTrait "Decrepitude" 0 0)
    in  5 * pyramidScore (otherScore t) + otherExcess t === n
        .&&. otherExcess t >= 0
        .&&. otherExcess t < 5 * (otherScore t + 1)

-- |
-- = Serialisation

-- | An aging object with rolls is written to JSON and read back
-- unchanged, whether the totals are given or inferred.
prop_agingRoundTrip :: Property
prop_agingRoundTrip = forAll (choose (-3, 30)) $ \d ->
    let rolls = [ AgingRoll (Just d) Nothing (Just "Str") Nothing
               , AgingRoll (Just 2) (Just 9) Nothing Nothing ]
        ag = defaultAging { addYears = 2, agingRolls = rolls }
    in  case Aeson.fromJSON (Aeson.toJSON ag) of
            Aeson.Success x -> x === ag
            _ -> property False

-- |
-- = The Aging Inference

-- The inference of aging rolls through `addInference`, which is the
-- entry point of both pre-game and in-game advancement.

-- | A character of the given age, with a Longevity Ritual of the
-- given score, the given Decrepitude score and points, and no
-- other aging modifiers.
mkChar :: Int -> Int -> (Int, Int) -> Character
mkChar a lr (ds, de) = Character
    { charID = "Test", concept = mkConcept, charTime = NoTime
    , memberOf = Nothing
    , traits = [ AgeTrait age0', OtherTraitTrait decr ]
    , entryTime = NoTime
    , pregameDesign = [], pregameAdvancement = []
    , pastAdvancement = [], futureAdvancement = []
    }
  where
    age0' = age0 { ageYears = a, longevityRitual = lr }
    decr = OtherTrait "Decrepitude" ds de

mkConcept :: CharacterConcept
mkConcept = CharacterConcept "Test" Grog Nothing [] []
                         Nothing Nothing Nothing Nothing
                         Nothing Nothing
                         (KeyPairList []) (KeyPairList [])

-- | An advancement of the given number of years with the given
-- changes.  Zero years makes a winter advancement, for which the
-- duration is inferred.
mkAdv :: Int -> [ ProtoTrait ] -> Advancement
mkAdv y chs = defaultAdvancement
    { mode = Practice
    , advSeason = SeasonTime Winter 1221
    , years = y
    , changes = chs
    }

-- | Run the aging inference for a character of the given age on
-- the given advancement.
runAging :: Int -> Int -> Advancement -> Augmented Advancement
runAging a lr = addInference (mkChar a lr (0,0))

-- | The total of the aging roll recorded in the aging change of
-- the advancement.
agingRollOf :: Augmented Advancement -> Maybe Int
agingRollOf ad = agingRoll =<< aging =<< agingPTOf ad

-- | The aging change of the advancement.
agingPTOf :: Augmented Advancement -> Maybe ProtoTrait
agingPTOf ad = listToMaybe [ p | p <- changes (explicitAdv ad)
                           , traitKey p == AgeKey ]

-- | The changes of the given kind made by the inference, whether
-- recorded by hand in the advancement or inferred from them.
changesOf :: TraitKey -> Augmented Advancement -> [ ProtoTrait ]
changesOf k ad = [ p | p <- changes (explicitAdv ad) ++ changes (inferredAdv ad)
                  , traitKey p == k ]

-- | A winter roll for a character of 37 years:  the total of 9 is
-- inferred from the die of 5 and the bonus of 4, the year is added
-- to the aging change, and nothing else happens.
prop_inferAgingRoll :: Property
prop_inferAgingRoll =
    agingRollOf ad === Just 9
    .&&. fmap addYears (aging =<< agingPTOf ad) === Just 1
    .&&. validation ad === [ Validated "Aging roll 9 (5) at age 38." ]
    .&&. null (changesOf (CharacteristicKey "Qik") ad)
    .&&. null (changesOf (OtherTraitKey "Decrepitude") ad)
  where ad = runAging 37 0 $ mkAdv 0
            [ defaultPT { aging = Just defaultAging { agingRollDie = Just 5 } } ]

-- | A winter roll of 7 for a character of 37 years:  the total of
-- 11 gives one aging point in the chosen characteristic, and the
-- matching Decrepitude point.
prop_inferAgingPoints :: Property
prop_inferAgingPoints =
    agingRollOf ad === Just 11
    .&&. [ agingPts p | p <- changesOf (CharacteristicKey "Str") ad ]
        === [ Just 1 ]
    .&&. [ points p | p <- changesOf (OtherTraitKey "Decrepitude") ad ]
        === [ Just 1 ]
  where ad = runAging 37 0 $ mkAdv 0
            [ defaultPT { aging = Just defaultAging
                            { agingRollDie = Just 7
                            , agingCharacteristic = Just "Str" } } ]

-- | A winter past the age limit without a roll:  an error reports
-- how many rolls are due.
prop_inferAgingMissing :: Property
prop_inferAgingMissing =
    validation ad === [ ValidationError
        "Aging roll required for each year past the age limit 35 (1 due, 0 given)." ]
  where ad = runAging 37 0 $ mkAdv 0 []

-- | A later life of 32 years from the age of 5 crosses the age
-- limit with two years to spare:  one roll is not enough, but the
-- roll given is still made.
prop_inferAgingDue :: Property
prop_inferAgingDue =
    validation ad === [ ValidationError
        "Aging roll required for each year past the age limit 35 (2 due, 1 given)."
        , Validated "Aging roll 7 (3) at age 37." ]
  where ad = runAging 5 0 $ mkAdv 32
            [ defaultPT { aging = Just defaultAging
                            { agingRolls = [ AgingRoll (Just 3) Nothing Nothing Nothing ] } } ]

-- | A character with a Longevity Ritual rolls on the table no
-- matter his age, but the roll is capped at 9 before the age
-- limit [ArM].
prop_inferAgingRitual :: Property
prop_inferAgingRitual =
    agingRollOf ad === Just 9
  where ad = runAging 30 4 $ mkAdv 0
            [ defaultPT { aging = Just defaultAging { agingRollDie = Just 10 } } ]

-- | Under a Longevity Ritual, a roll is due for every year, even
-- before the age limit.
prop_inferAgingRitualDue :: Property
prop_inferAgingRitualDue =
    validation ad === [ ValidationError
        "Aging roll required for each year under the Longevity Ritual (1 due, 0 given)." ]
  where ad = runAging 25 4 $ mkAdv 0 []

-- | A low roll under a Longevity Ritual means no apparent aging,
-- as on any other year.
prop_inferAgingRitualApparent :: Property
prop_inferAgingRitualApparent =
    agingRollOf ad === Just 0
    .&&. fmap deltaYounger (aging =<< agingPTOf ad) === Just 1
  where ad = runAging 25 4 $ mkAdv 0
            [ defaultPT { aging = Just defaultAging { agingRollDie = Just 1 } } ]

-- | The total of the aging roll is optional:  a roll given
-- directly, with no die, is used as it is.
prop_inferAgingGivenTotal :: Property
prop_inferAgingGivenTotal =
    agingRollOf ad === Just 9
    .&&. validation ad
        === [ Validated "Aging roll 9 (no die) at age 38." ]
  where ad = runAging 37 0 $ mkAdv 0
            [ defaultPT { aging = Just defaultAging { agingRoll = Just 9 } } ]

-- | The total of the aging roll is optional in the other direction
-- too:  when both the die and the total are given, the total is
-- kept and the total inferred from the die is discarded.
prop_inferAgingTotalOverride :: Property
prop_inferAgingTotalOverride =
    agingRollOf ad === Just 20
  where ad = runAging 37 0 $ mkAdv 0
            [ defaultPT { aging = Just defaultAging
                            { agingRollDie = Just 5
                            , agingRoll = Just 20 } } ]

-- |
-- = Crises

-- | The crisis table, at the boundaries between outcomes.
prop_crisisTable :: Bool
prop_crisisTable =
    and [ crisisTable r == msg | (r, msg) <- rows ]
  where
    rows :: [ (Int, String) ]
    rows = [ (7, "Bedridden for a week.")
           , (8, "Bedridden for a week.")
           , (9, "Bedridden for a month.")
           , (14, "Bedridden for a month.")
           , (15, "Minor illness:  Stamina stress roll of 3+ or CrCo 20 to survive.")
           , (16, "Serious illness:  Stamina stress roll of 6+ or CrCo 25 to survive.")
           , (17, "Major illness:  Stamina stress roll of 9+ or CrCo 30 to survive.")
           , (18, "Critical illness:  Stamina stress roll of 12+ or CrCo 35 to survive.")
           , (19, "Terminal illness:  CrCo 40 required to survive.") ]

-- | A crisis on the aging table requires a crisis die and aging
-- points;  both are checked and reported when missing.
prop_inferCrisisMissing :: Property
prop_inferCrisisMissing =
    validation ad ===
      [ Validated "Aging roll 13 (8) at age 46."
      , ValidationWarning "Crisis at age 46 (aging roll 13)."
      , ValidationError "Crisis at age 46: the crisis die is not recorded."
      , ValidationError "The crisis requires 5 aging points, in any characteristics, to reach the next level in Decrepitude; none are recorded on the characteristics." ]
  where ad = runAging 45 0 $ mkAdv 0
            [ defaultPT { aging = Just defaultAging { agingRollDie = Just 8 } } ]

-- | A crisis with the die and the aging points recorded:  the
-- crisis table is applied to the die, using the Decrepitude score
-- reached by the points.
prop_inferCrisisResolved :: Property
prop_inferCrisisResolved =
    validation ad ===
      [ Validated "Aging roll 13 (8) at age 46."
      , ValidationWarning "Crisis at age 46 (aging roll 13)."
      , Validated "Crisis roll 9 (3) at age 46: Bedridden for a month." ]
    .&&. agingRollOf ad === Just 13
    .&&. [ points p | p <- changesOf (OtherTraitKey "Decrepitude") ad ]
        === [ Just 5 ]
  where ad = runAging 45 0 $ mkAdv 0
            [ defaultPT { aging = Just defaultAging { agingRollDie = Just 8
                                                    , crisisDie = Just 3 } }
            , defaultPT { protoTrait = CharacteristicKey "Com"
                        , agingPts = Just 5 } ]

-- | The aging points a crisis calls for bring Decrepitude to its
-- next level, whatever the character's current score:  the points
-- needed and the crisis roll both use the new level.
prop_inferCrisisDecrepitude :: Property
prop_inferCrisisDecrepitude =
    validation ad ===
      [ Validated "Aging roll 13 (8) at age 46."
      , ValidationWarning "Crisis at age 46 (aging roll 13)."
      , Validated "Crisis roll 18 (10) at age 46: Critical illness:  Stamina stress roll of 12+ or CrCo 35 to survive." ]
  where ad = addInference (mkChar 45 0 (2,3)) $ mkAdv 0
            [ defaultPT { aging = Just defaultAging { agingRollDie = Just 8
                                                    , crisisDie = Just 10 } }
            , defaultPT { protoTrait = CharacteristicKey "Com"
                        , agingPts = Just 12 } ]

-- | The aging points recorded on a crisis must total the number
-- the table calls for.
prop_inferCrisisPointsWrong :: Property
prop_inferCrisisPointsWrong =
    validation ad ===
      [ Validated "Aging roll 13 (8) at age 46."
      , ValidationWarning "Crisis at age 46 (aging roll 13)."
      , ValidationError "Crisis at age 46: the crisis die is not recorded."
      , ValidationError "The crisis requires 5 aging points, in any characteristics, to reach the next level in Decrepitude; 3 are recorded on the characteristics." ]
  where ad = runAging 45 0 $ mkAdv 0
            [ defaultPT { aging = Just defaultAging { agingRollDie = Just 8 } }
            , defaultPT { protoTrait = CharacteristicKey "Com"
                        , agingPts = Just 3 } ]

-- | Aging points recorded without a crisis contradict the table,
-- which places the points itself.
prop_inferAgingPointsSpurious :: Property
prop_inferAgingPointsSpurious =
    validation ad ===
      [ Validated "Aging roll 9 (5) at age 38."
      , ValidationError "Aging points recorded without a crisis on the aging table." ]
  where ad = runAging 37 0 $ mkAdv 0
            [ defaultPT { aging = Just defaultAging { agingRollDie = Just 5 } }
            , defaultPT { protoTrait = CharacteristicKey "Com"
                        , agingPts = Just 1 } ]

agingTests :: [(String, Property)]
agingTests =
    [ ("explicit changes precede inferred changes", property prop_explicitBeforeInferred)
    , ("ArM.Trait.Aging: no apparent aging on 2 or less", property prop_agingTable_noApparentAging)
    , ("ArM.Trait.Aging: plain years from 3 to 12", property prop_agingTable_plainYears)
    , ("ArM.Trait.Aging: crisis on 13 and 22+", property prop_agingTable_crisis)
    , ("ArM.Trait.Aging: named characteristics from 14 to 21", property prop_agingTable_rows)
    , ("ArM.Trait.Aging: summary of the aging table", property prop_agingTable_summary)
    , ("advanceAge adds the years of the aging object", property prop_advanceAge_years)
    , ("advanceAge moves the apparent age behind", property prop_advanceAge_apparent)
    , ("advanceAge enters ritual and bonus", property prop_advanceAge_ritual)
    , ("Decrepitude increases as an Ability", property prop_decrepitude17)
    , ("updateOther splits points into score and remainder", property prop_updateOther)
    , ("aging objects round trip through JSON", property prop_agingRoundTrip)
    , ("aging inference computes the roll and the year", property prop_inferAgingRoll)
    , ("aging inference applies the aging table", property prop_inferAgingPoints)
    , ("aging inference reports missing rolls", property prop_inferAgingMissing)
    , ("aging inference counts the rolls due", property prop_inferAgingDue)
    , ("aging inference caps the roll under a ritual", property prop_inferAgingRitual)
    , ("aging inference demands rolls under a ritual", property prop_inferAgingRitualDue)
    , ("aging inference moves apparent age under a ritual", property prop_inferAgingRitualApparent)
    , ("aging inference keeps a total given without a die", property prop_inferAgingGivenTotal)
    , ("aging inference keeps a total given with the die", property prop_inferAgingTotalOverride)
    , ("ArM.Trait.Aging: the crisis table", property prop_crisisTable)
    , ("aging inference requires the crisis die", property prop_inferCrisisMissing)
    , ("aging inference resolves the crisis roll", property prop_inferCrisisResolved)
    , ("aging inference reaches the next Decrepitude level", property prop_inferCrisisDecrepitude)
    , ("aging inference checks the crisis points", property prop_inferCrisisPointsWrong)
    , ("aging inference rejects points without a crisis", property prop_inferAgingPointsSpurious)
    ]
