{-# LANGUAGE DeriveGeneric #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Covenant.Finances
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer :  hg+gamer@schaathun.net
--
-- Description :  The yearly finances of a covenant.
--
-- The finances are inferred once a year, in Winter.  Income is
-- inferred from the income sources among the covenant's
-- possessions, and expenditure from the covenfolk:  one pound per
-- point of inhabitants, plus writing materials, weapons and
-- armour, and laboratories, less the pounds saved by labourers.
-- The savings of the covenant change by the difference, and the
-- accounts are recorded as validation messages on the covenant's
-- Winter advancement.
--
-- The vis economy runs alongside:  the yield of every vis source
-- is harvested in its harvest season, Winter by default, and
-- added to the covenant's vis stock of the same Art.
--
-- Not yet implemented:  inflation, craftsmen's cost savings, cost
-- savings from magic, and vis paid out to members.
--
-----------------------------------------------------------------------------
module ArM.Covenant.Finances (
          -- * The yearly covenant finances
          cvgFinances
          -- * The vis economy
        , cvgVisHarvest
        , addVisStock
        , addVisPawns
        , harvestSeason
          -- * Covenfolk counted in points of inhabitants
        , FolkPoints(..)
        , noFolk
        , totalInhabitants
        , servantsTotal
        , teamstersTotal
          -- * Expenditure items
        , weaponsArmourPounds
        , labourerSaving
       ) where

import ArM.Types.Harm
import ArM.Types.Advancement
import ArM.Saga.Context
import ArM.Character ( characterType, characterLab )
import ArM.Trait
import ArM.Story
import ArM.Processing ( addCovenantValidation )
import ArM.Helper

import Data.Char ( toLower )
import Data.List ( insert, intercalate, isInfixOf, sort )
import Data.Maybe

-- |
-- = Covenfolk in points of inhabitants
--
-- Magi count five points of inhabitants each, companions three,
-- grogs and other one-point staff one, and specialists two [Cov].

-- | The covenfolk of a covenant counted in points of inhabitants.
data FolkPoints = FolkPoints
     { fpMagi :: Int        -- ^ magi, five points each
     , fpCompanions :: Int  -- ^ companions, three points each
     , fpGrogs :: Int       -- ^ grogs and dependents, one point each
     , fpSpecialists :: Int -- ^ specialists and craftsmen, two points each
     , fpServants :: Int    -- ^ servants listed, one point each
     , fpTeamsters :: Int   -- ^ teamsters listed, one point each
     , fpLabourers :: Int   -- ^ labourers, one point each
     } deriving ( Eq, Show )

-- | A covenant with no covenfolk at all.
noFolk :: FolkPoints
noFolk = FolkPoints 0 0 0 0 0 0 0

-- | The points of inhabitants listed on the covenant's own roster;
-- servants, teamsters, and labourers are counted separately.
listedPoints :: FolkPoints -> Int
listedPoints f = fpMagi f + fpCompanions f + fpGrogs f + fpSpecialists f

-- | The servants of the covenant.  One servant is needed for every
-- five points of other covenfolk [Cov];  servants listed on the
-- roster count towards the need.
servantsTotal :: FolkPoints -> Int
servantsTotal f = max (fpServants f) (listedPoints f // 5)

-- | The teamsters of the covenant.  One teamster is needed for
-- every ten points of the other covenfolk, but labourers need less
-- service and subtract two points each [Cov];  teamsters listed on
-- the roster count towards the need.
teamstersTotal :: FolkPoints -> Int
teamstersTotal f = max (fpTeamsters f)
       (max 0 (listedPoints f + servantsTotal f - 2*fpLabourers f) // 10)

-- | The total points of inhabitants, including the servants and
-- teamsters needed to run the covenant [Cov].
totalInhabitants :: FolkPoints -> Int
totalInhabitants f = listedPoints f + servantsTotal f
                         + teamstersTotal f + fpLabourers f

-- |
-- = Expenditure items

-- | The yearly cost of weapons and armour:  one pound per 320
-- points [Cov].  A standard outfit for a grog is 32 points.
weaponsArmourPounds :: Int -> Int
weaponsArmourPounds n = (32*n) // 320

-- | The pounds saved by labourers, one each [Cov].  The saving is
-- capped at half the provisions, which are five pounds per ten
-- points of inhabitants.
labourerSaving :: Int -> Int -> Int
labourerSaving n inhabitantPoints
    = min n (((5*inhabitantPoints) // 10) // 2)

-- |
-- = The finances of a covenant

-- | The yearly accounts of a covenant:  the income inferred from
-- the income sources, the expenditure inferred from the
-- covenfolk, and the quantities both are computed from.  The
-- accounts are computed once a year and shared by the report on
-- the covenant's advancement and the update of the savings.
data Accounts = Accounts
     { income :: Int                -- ^ total annual income, in pounds
     , sources :: [ String ]        -- ^ the income sources
     , folk :: FolkPoints           -- ^ the covenfolk in points of inhabitants
     , inhab :: Int                 -- ^ total points of inhabitants
     , servants :: Int              -- ^ servants, listed or needed
     , teamsters :: Int             -- ^ teamsters, listed or needed
     , literate :: [ String ]       -- ^ covenfolk needing writing materials
     , weapons :: Int               -- ^ weapons and armour counted
     , labPounds :: Int             -- ^ pounds for laboratories
     , saving :: Int                -- ^ pounds saved by labourers
     , savings :: Maybe Possession  -- ^ the savings, if any
     , expenditure :: Int           -- ^ total yearly expenditure, in pounds
     } deriving ( Eq, Show )

-- | Infer the yearly accounts of a covenant from its possessions
-- and covenfolk;  see the module description.  Buildings,
-- consumables, provisions, and wages sum to one pound per point of
-- inhabitants, plus writing materials, weapons and armour, and
-- laboratories, less the pounds saved by labourers.
covenantAccounts :: AdvContext -> Covenant -> Accounts
covenantAccounts ctx cov = Accounts
     { income = covenantIncome cov
     , sources = incomeSources cov
     , folk = fp
     , inhab = inhabPts
     , servants = servantsTotal fp
     , teamsters = teamstersTotal fp
     , literate = literati
     , weapons = weaponsNo
     , labPounds = labNo
     , saving = savingPts
     , savings = savingsPossession cov
     , expenditure = inhabPts + length literati
                       + weaponsArmourPounds weaponsNo + labNo - savingPts
     }
  where fp = covenFolkPoints ctx cov
        literati = literateCovenfolk ctx cov
        weaponsNo = sum (map count (filter isArmed (possessions cov)))
        labNo = length (labs cov)
              + length (filter (isJust . characterLab)
                               (covenFolkCharacters ctx cov))
        inhabPts = totalInhabitants fp
        savingPts = labourerSaving (fpLabourers fp) inhabPts

-- | Infer the yearly finances of a covenant and update its savings.
-- The accounts are recorded as validation messages on the
-- covenant's current advancement;  see the module description.
cvgFinances :: AdvContext -> Covenant -> Covenant
cvgFinances ctx cov
   | not tracked = cov
   | otherwise = updateSavings delta
               $ addCovenantValidation (financeReport a) cov
  where a = covenantAccounts ctx cov
        tracked = hasCovenFolk cov || income a > 0 || isJust (savings a)
        delta = income a - expenditure a

-- | Does the covenant have any covenfolk recorded?
hasCovenFolk :: Covenant -> Bool
hasCovenFolk = not . null . covenFolkID

-- | The total annual income of the covenant, inferred from the
-- income sources among its possessions.
covenantIncome :: Covenant -> Int
covenantIncome = sum . map silverYield . possessions

-- | The names of the income sources of the covenant.
incomeSources :: Covenant -> [ String ]
incomeSources cov = [ name p | p <- possessions cov, silverYield p /= 0 ]

-- | The savings of the covenant, the first possession holding
-- silver.
savingsPossession :: Covenant -> Maybe Possession
savingsPossession = listToMaybe . filter ((> 0) . silver) . possessions

-- | Change the savings of the covenant by the given amount.  A
-- surplus is added to the savings, or recorded as new savings if
-- the covenant has none;  a deficit that cannot be covered is
-- reported but not recorded.
updateSavings :: Int -> Covenant -> Covenant
updateSavings 0 cov = cov
updateSavings delta cov
   | (before, p:after) <- break holdsSilver (possessions cov)
       = cov { possessions = before ++ p { silver = silver p + delta }:after }
   | delta > 0
       = cov { possessions = sort
                  (defaultPossession { itemName = Just "Savings"
                                     , silver = delta }:possessions cov) }
   | otherwise
       = addCovenantValidation
           [ ValidationWarning $ "Covenant has no savings to cover a deficit of "
             ++ show (negate delta) ++ " pounds; the debt is not recorded." ] cov
  where holdsSilver p = silver p > 0

-- | Is the possession a weapon or armour?
isArmed :: Possession -> Bool
isArmed p = isWeapon p || isArmour p

-- | The characters of the covenant, looked up in the saga.
covenFolkCharacters :: AdvContext -> Covenant -> [ Character ]
covenFolkCharacters ctx cov = filterNothing
    [ lookupCharacter k ctx | k <- covenFolkID cov ]

-- | The covenfolk of the covenant counted in points of
-- inhabitants;  characters by type, and staff possessions by kind.
covenFolkPoints :: AdvContext -> Covenant -> FolkPoints
covenFolkPoints ctx cov = foldl countStaff (foldl countChar noFolk chars)
                          (possessions cov)
  where chars = covenFolkCharacters ctx cov
        countChar f c = case characterType c of
            Magus -> f { fpMagi = fpMagi f + 5 }
            Companion -> f { fpCompanions = fpCompanions f + 3 }
            Grog -> f { fpGrogs = fpGrogs f + 1 }
        countStaff f p = case staff p of
            Just (Specialist _) -> f { fpSpecialists = fpSpecialists f + 2 }
            Just (CovenGrog _) -> f { fpGrogs = fpGrogs f + count p }
            Just Labourer -> f { fpLabourers = fpLabourers f + count p }
            Just Servant -> f { fpServants = fpServants f + count p }
            Just Teamster -> f { fpTeamsters = fpTeamsters f + count p }
            _ -> f

-- | The covenfolk who need writing materials:  each magus, and
-- those who work with books, scribes, bookbinders, and
-- illuminators [Cov].  Literate covenfolk who do not use letters in
-- their role are not charged.
literateCovenfolk :: AdvContext -> Covenant -> [ String ]
literateCovenfolk ctx cov = map name magi
                        ++ [ name c | c <- others, isBookTrader (traits c) ]
                        ++ [ name p | p <- possessions cov
                             , Just (Specialist ts) <- [ staff p ]
                             , isBookTrader ts ]
  where chars = covenFolkCharacters ctx cov
        magi = filter ((== Magus) . characterType) chars
        others = filter ((/= Magus) . characterType) chars

-- | Does the trait list include a trade in books?
isBookTrader :: [ Trait ] -> Bool
isBookTrader ts = any (isBookTrade . abilityName) (filterTrait ts)

-- | Is the ability a trade in books, scribe, bookbinder, or
-- illuminator?
isBookTrade :: String -> Bool
isBookTrade s = any (`isInfixOf` map toLower s)
                  [ "scribe", "bookbind", "illuminat" ]

-- | The yearly accounts of the covenant, as validation messages.
financeReport :: Accounts -> [ Validation ]
financeReport a = filterNothing
    [ incomeMsg
    , Just $ Validated $ "Inhabitants: " ++ show (inhab a)
        ++ " points of covenfolk, "
        ++ "including " ++ show (servants a) ++ " servants and "
        ++ show (teamsters a) ++ " teamsters needed to run the covenant."
    , Just $ Validated $ "Expenditure: " ++ show (expenditure a) ++ " pounds; "
        ++ show (inhab a) ++ " for inhabitants, "
        ++ show (length (literate a))
        ++ " for writing materials (" ++ intercalate ", " (literate a) ++ "), "
        ++ show (weaponsArmourPounds (weapons a))
        ++ " for weapons and armour, and "
        ++ show (labPounds a) ++ " for laboratories, less "
        ++ show (saving a) ++ " saved by labourers."
    , savingsMsg
    ]
  where incomeMsg | income a == 0 && null (sources a)
                      = Just $ ValidationWarning
                          "No income sources; the covenant lives off its savings."
                  | otherwise = Just $ Validated
                      $ "Income: " ++ show (income a) ++ " pounds per year from "
                      ++ intercalate ", " (sources a) ++ "."
        savingsMsg = case savings a of
            Nothing -> Just $ ValidationWarning
                "Covenant has no savings; income and expenditure are not recorded."
            Just p -> Just $ Validated
                $ "Finances: savings of " ++ show (silver p)
                ++ " pounds change by " ++ show (income a - expenditure a)
                ++ " to " ++ show (silver p + income a - expenditure a)
                ++ " pounds."

-- |
-- = The vis economy
--
-- Vis sources are possessions yielding a number of pawns of vis
-- per year, harvested in a given season.  Vis stocks are
-- possessions holding pawns of vis, one possession per Art.

-- | The season in which a vis source is harvested:  the `harvest`
-- option of the source, Winter, the season of the yearly
-- accounts, by default.
harvestSeason :: Possession -> Season
harvestSeason = fromMaybe Winter . visTime

-- | Harvest the vis of a covenant's vis sources in the given
-- season and add it to the vis stock.  The harvest of each source
-- is recorded as a validation message on the covenant's current
-- advancement;  sources without an art, or without a positive
-- yield, are reported as warnings.
cvgVisHarvest :: Season -> Covenant -> Covenant
cvgVisHarvest s cov0 = foldl harvest cov0 dueSources
  where dueSources = filter ((== s) . harvestSeason)
                     (filter isVisSrc (possessions cov0))
        harvest cov src = case visArt src of
            Nothing -> addCovenantValidation
                [ ValidationWarning $ "Vis source " ++ name src
                  ++ " has no art; no vis harvested." ] cov
            Just a | n > 0 -> record a n src cov
                   | otherwise -> addCovenantValidation
                [ ValidationWarning $ "Vis source " ++ name src
                  ++ " yields no vis." ] cov
              where n = visYield src
        record a n src cov = addCovenantValidation
            [ Validated $ "Harvested " ++ show n ++ " pawns of " ++ a
              ++ " vis from " ++ name src ++ "." ]
            $ cov { possessions = addVisStock a n (possessions cov) }

-- | Add n pawns of vis of the given Art to the vis stock among
-- the possessions.  The stock of the same Art is increased if
-- there is one, and otherwise the vis is recorded as a new
-- stock, named for its Art.
addVisStock :: String -> Int -> [ Possession ] -> [ Possession ]
addVisStock a n ps = case break isStock ps of
    (before, p:after) -> maybe (insert (newVis a n) (before ++ p:after))
                              (\p' -> before ++ p':after)
                              (addVisPawns n p)
    (before, []) -> insert (newVis a n) before
  where isStock p = isVis p && visArt p == Just a

-- | Add n pawns of vis to a vis stock.  Loose vis, one pawn per
-- item, is added to the count;  vis held in a single multi-pawn
-- item is added to the pawns of the item;  vis that cannot be
-- added to a stock of several multi-pawn items gives Nothing, and
-- is recorded as a stock of its own.
addVisPawns :: Int -> Possession -> Maybe Possession
addVisPawns n p
    | pawns p == 1 = Just p { itemCount = count p + n }
    | count p == 1 = Just p { pawns = pawns p + n }
    | otherwise = Nothing

-- | A new vis stock of n pawns of the given Art, held in a single
-- item named for the Art.
newVis :: String -> Int -> Possession
newVis a n = defaultPossession { itemName = Just (a ++ " vis")
                               , itemArt = Just a
                               , pawns = n }
