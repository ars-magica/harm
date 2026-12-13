{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Saga.Advancement
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  In-game Advancement of Sagas, Covenants, and Characters.
--
-- Where pre-game advancement can be done independently for each covenant
-- and each character, in-game advancement is interdependent.  Conflicts
-- over books and other resources must be resolved, and source qualities
-- may be inferred from other entitites.
--
-- The saga is advanced one season at a time by 'stepSaga', which applies
-- a series of steps in order.  Every step takes the same arguments: the
-- 'AdvContext' and the entity being advanced, e.g.
-- @AdvContext -> Character -> Character@ for a character step.
-- The context gives every step access to any character or covenant in
-- the saga, at the season being computed as well as at any earlier
-- season; see "ArM.Saga.Context".  A step that needs no context simply
-- ignores it, so that new dependencies can be added to a step without
-- changing the pipeline.
--
-- The pipeline functions 'advanceSaga' and 'stepSaga' should not be
-- confused with the `Advance` class, which handles the initial state
-- ('prepare') and season bookkeeping for each entity type.
--
-----------------------------------------------------------------------------
module ArM.Saga.Advancement ( advanceSaga
                        , Advance(..)
                        , Validation(..)
                        ) where

import Data.List
import Data.Maybe ( isJust, isNothing )
import qualified Data.Map as M

import ArM.Character
import ArM.Covenant
import ArM.Processing
import ArM.Trait
import ArM.Story
import ArM.Types.Harm
import ArM.Helper
import ArM.Saga.Context

import ArM.Debug.Trace

-- * Types

-- |
-- The Advance class represents objects which change state from
-- season to season.
--
-- Normally only Saga objects should be advanced explicitly.
-- Other instances exist for internal use in the Saga instance.
class Timed a => Advance a where

    -- | Next season - if this is undefined (e.g. at GameStart),
    -- the time of the next advancement is returned.
    nextSeason :: a -> SeasonTime
    nextSeason c | ssn == GameStart = ns
                 | ssn == NoTime = ns
                 | otherwise = seasonNext ssn
       where ssn = season c
             ns = nextAdvancement c

    -- | Next season with an advancement defined
    nextAdvancement :: a -> SeasonTime

    -- | Compute the initial state if no state is recorded.
    -- The prepare function is applied when the object is read from file.
    -- It is handled differently from in-game advancement, because character
    -- generation is independent of any other characters in the game.
    -- Thus CharGen advancement never has to infer stats from other objects
    -- or check for cross-consistency.
    --
    -- The default implementation is the identity function, which is
    -- sufficient for types which starts with a default state and do
    -- not suport pre-game advancement.
    prepare :: a -> a
    prepare = id

-- | The saga can be advanced with the same class methods as
-- characters and covenants.  When the saga advances, all its
-- characters and covenants advance accordingly.
instance Advance Saga where
   nextAdvancement saga  = min charnext covnext
      where charnext = M.foldr min NoTime $ M.map nextAdvancement $ characters saga
            covnext = M.foldr min NoTime $ M.map nextAdvancement $ covenants saga


-- |
-- The `Advance` instance is very similar to that of `Character`, but has to
-- be implemented separately to account for different advancement classes.
instance Advance Covenant where
   nextAdvancement c = f $ futureCovAdvancement c
       where f [] = NoTime
             f (x:_) = caSeason x
   prepare = covGen


instance Advance Character where
   nextAdvancement = f . futureAdvancement
       where f [] = NoTime
             f (x:_) = season x
   prepare = prepareCharacter

-- * Saga Advancement
--
-- | Advance the Saga according to timestamp in the SagaFile.
--
-- The result is one `Saga` object per season, in chronological
-- order; each object is the state of the saga at the end of that
-- season.  The history is threaded through the computation, so that
-- every step can query the state of any entity at any season
-- already computed; see "ArM.Saga.Context".
advanceSaga :: Saga -> [ Saga ]
advanceSaga saga = reverse $ saga:advanceSaga' (advSeasons saga) hist0 saga
    where hist0 = M.singleton (seasonTime saga) saga

-- | Advance the saga through the given seasons, accumulating the
-- computed states as history.
advanceSaga' :: [ SeasonTime ] -> SagaHistory -> Saga -> [ Saga ]
advanceSaga' [] _ _ = []
advanceSaga' (t:ts) hist saga0 = n:advanceSaga' ts (addState n hist) n
    where n = advanceTo t hist saga0

-- | Advance the saga until the given season is reached, collecting
-- every intermediate state in the history.
advanceTo :: SeasonTime -> SagaHistory -> Saga -> Saga
advanceTo t hist saga
    | NoTime == nextSeason saga = saga
    | t < nextSeason saga = saga
    | otherwise = advanceTo t (addState saga' hist) saga'
    where saga' = stepSaga hist saga

-- | Add a computed saga state to the history.
addState :: Saga -> SagaHistory -> SagaHistory
addState s = M.insert (seasonTime s) s

-- | Map an advancement step on every covenant.  Every covenant has
-- a current advancement in every season:  'initCovAdvancement'
-- records an empty one when the covenant has nothing planned, so
-- the step is always applied.  This differs from 'charMap', which
-- leaves idle characters alone, for they keep the previous
-- season's advancement as their current one.
covenMap :: ( AdvContext -> Covenant -> Covenant ) -> AdvContext -> Saga -> Saga
covenMap f ctx st = st { covenants = M.map g $ covenants st }
     where g c = f ctx c

-- | Map an advancement step on every character.  Characters with no
-- current advancement are left alone.
--
-- The step is applied only when the current advancement belongs to
-- the season being processed.  A character waiting for their next
-- advancement keeps the previous season's advancement as current,
-- and applying a step to it again would repeat its trait changes
-- and duplicate its validations.
charMap :: ( AdvContext -> Character -> Character ) -> AdvContext -> Saga -> Saga
charMap f ctx st = st { characters = M.map g $ characters st }
     where g c = h (mhead $ pastAdvancement c) c
           h Nothing c = c
           h (Just a) c | season a == acSeason ctx = f ctx c
                        | otherwise = c

-- ** Advancement step

-- | Advance the saga forward by one season.
--
-- This applies a series of steps in order.  Each step receives the
-- context: the season, the state of the saga as updated by the
-- preceding steps, and the history of completed seasons.
stepSaga :: SagaHistory -> Saga -> Saga
stepSaga hist saga0 = foldl step (bumpSagaSeason saga0) steps
    where ssn = nextSeason saga0
          step s f = f (AdvContext ssn s hist) s
          steps = [ stepInit                    -- initialise characters
                  , stepCovenFolk               -- initialise covenants and covenfolk
                  , stepMembership              -- update covenant affiliation
                  , stepFinances                -- covenant finances, inferred each Winter
                  , stepVisHarvest              -- harvest vis from the sources in season
                  , stepBook                    -- look up books and check for conflict
                  , charMap chgSQ               -- infer SQ on individual characters
                  , charMap chgRepeat           -- check for repeated reading of tractatus
                  , charMap chgWrite            -- create new books on copying and authoring
                  , stepTransfer                -- give possessions to other characters or covenants
                  , covenMap cvgStep            -- advance individual covenants
                  , charMap chgStep              -- advance individual characters
                  , charMap chgValidate          -- validate characters individually
                  ]

-- | Advance the saga forward by one season.
bumpSagaSeason :: Saga -> Saga
bumpSagaSeason saga = trace ("[bumpSagaSeason] "++show s) $ saga { seasonTime = s }
    where s = nextSeason saga

-- | Initialise characters
stepInit :: AdvContext -> Saga -> Saga
stepInit ctx st = st { characters = M.map g $ characters st }
      where g = initAdvancement $ acSeason ctx

-- | Initialise covenants and update covenfolk
stepCovenFolk :: AdvContext -> Saga -> Saga
stepCovenFolk ctx = covenMap f ctx
      where f ctx' = cvgCovenFolk ctx' . initCovAdvancement (acSeason ctx')


-- | Update characters to reflect covenant affiliation
stepMembership :: AdvContext -> Saga -> Saga
stepMembership _ st = st { characters = ch, covenants = cvs }
     where clear x = x { memberOf = Nothing }
           ch0 = M.map clear $ characters st
           (ch, cvs) = foldl f (ch0, covenants st) $ M.toList $ covenants st
           f (ch', cvs') (k, x)
              = ( updateMembership ch' (covenFolkID x) (harmKey x)
                , M.adjust (addValidationCov $ badCovenFolk x) k cvs' )

-- | Validation errors for covenfolk keys that are not characters.
badCovenFolk :: Covenant -> [ Validation ]
badCovenFolk x = [ ValidationError
                     ("Non-character key in covenfolk list: " ++ show k)
                 | k <- covenFolkID x, not (isCharacterKey k) ]
    where isCharacterKey (CharacterKey _) = True
          isCharacterKey _ = False

-- | Add validation messages to a covenant.  A covenant without a
-- current advancement, where there is nothing to attach the
-- messages to, is left alone.
addValidationCov :: [ Validation ] -> Covenant -> Covenant
addValidationCov [] c = c
addValidationCov vs c = addCovenantValidation vs c

-- | Update all covenfolk of one covenant with new `memberOf` value.
updateMembership :: M.Map String Character -> [ HarmKey ] -> HarmKey
                 -> M.Map String Character
updateMembership ch [] _ = ch
updateMembership ch (k:ks) ck = updateMembership ch' ks ck
    where ch' = updateMembership' ch k ck

-- | Update one covenfolk with new `memberOf` value; keys that are
-- not characters are reported by `badCovenFolk` and ignored here.
updateMembership' :: M.Map String Character -> HarmKey -> HarmKey
                  -> M.Map String Character
updateMembership' ch (CharacterKey k) ck = M.adjust (updateCharMembership ck) k ch
updateMembership' ch _ _ = ch

-- | Update the `memberOf` attribute of a `Character` object.
updateCharMembership :: HarmKey -> Character -> Character
updateCharMembership (CovenantKey k) ch = f (memberOf ch)
    where f Nothing = ch { memberOf = Just k }
          f (Just m) = addCharacterValidation
               [ ValidationError $ "Character is member of two covenants: "
                 ++ k ++ " and " ++ m ++ "." ] ch
updateCharMembership _ ch = addCharacterValidation val ch
   where val = [ValidationError "Programming error: Non-covenant key for character."]


-- |
-- * Book Management

-- $books
-- The book validation consists of several steps.
-- 1. `addBooks` add book objects to the character for each book key.
--    A ValidationError is created if the book is not found.
-- 2. `bookCollision` checks for conflicting use requests
-- 3. The source quality is inferred from the book, and a manually
--    entered source quality is checked against the book, by
--    `readingSQ` in the character step `chgSQ`.
-- 4. Repeat reading of tractatus is checked by the character step
--    `chgRepeat`; the `reread` count of the book stats gives the
--    number of times the text can be read.
-- 5. New books are created when the character copies or writes one,
--    by the character step `chgWrite`; the new text becomes a
--    possession of the character.

-- | Validation and inference concerning books.
stepBook :: AdvContext -> Saga -> Saga
stepBook ctx = bookCollision ctx . addBooks ctx

-- |
-- Find books in the covenants or character and add to the advancements
-- for characters who use them.
--
-- Note that books are currently only taken from the character's covenant.
-- This will have to be extended to allow reading as a guest, and books
-- borrowed from other characters or covenants.
addBooks :: AdvContext -> Saga -> Saga
addBooks = charMap chgBook

-- | Add validation errors to Character advancements where a book
-- is oversubscribed.
bookCollision :: AdvContext -> Saga -> Saga
bookCollision = covenMap bookCollisionCov

bookCollisionCov :: AdvContext -> Covenant -> Covenant
bookCollisionCov ctx cv = addCovenantValidation (bkCollisions rq av) cv
      where rq = countRequires ctx cv
            av = possessions cv

-- | Count uses of books in an advancement step
countRequires :: AdvContext
              -> Covenant  -- ^ List of character advancement steps for one season
              -> [(HarmKey,Int)]       -- ^ List of books with number of users
countRequires ctx = countRepetitions . listRequires ctx

-- | Get a list of books used in the season
listRequires :: AdvContext -> Covenant -> [HarmKey]
listRequires ctx = sort . foldl (++) []
                  . map ( requires . contractAdvancement . chgCurrentAdv )
                  . covenFolk (acSaga ctx)



-- | Check for oversubscribed books reporting as a list of Validation
-- objects.
bkCollisions :: [(HarmKey,Int)]  -- ^ List of books and numbers of subscribers.
             -> [Possession]     -- ^ List of available books
             -> [Validation]  -- ^ Verification or error for each book checked.
bkCollisions bcs bks = f bcs $ sort bks
   where  f [] _ = []
          f _ [] = []
          f (c:cs) (b:bs) | fst c < harmKey b = f cs (b:bs)
                          | fst c > harmKey b = f (c:cs) bs
                          | otherwise = val c b:f cs bs
          val c b | count b < snd c = ValidationError $ name b ++ " is oversubscribed"
                  | otherwise = Validated $ name b ++ " is available."

-- |
-- * Possession Transfers

-- | Infer acquire and lose changes from the give changes of the
-- current character advancements.
--
-- A give change is a change naming a possession of the character
-- and a recipient, another character or a covenant, to which it is
-- given.  The possession is looked up among the possessions of
-- the giver, and the count of the change is the number of items
-- given away, one by default.  The change is replaced by inferred
-- changes:  the giver's advancement receives a change taking the
-- items away, and the recipient acquires them, a covenant outright
-- and a character through the current advancement, a fresh one
-- being recorded if the recipient has none for the season.
-- Possessions which are not owned and recipients which are not
-- found are reported as validation errors.  The give change is
-- consumed by the transfer and not applied as the possession
-- change it would otherwise seem to be.
stepTransfer :: AdvContext -> Saga -> Saga
stepTransfer ctx saga = foldl give saga gifts
  where t = acSeason ctx
        -- the give changes of the season, with the key of the giver
        gifts = [ (k, p) | (k, c) <- M.toList $ characters saga
                , season (chgCurrentAdv c) == t
                , p <- advChanges c
                , isJust $ gives p ]
        -- the changes of the current advancement, explicit and
        -- inferred;  books created and delivered to the covenant
        -- library give themselves away through inferred changes
        advChanges c = changes (explicitAdv ca) ++ changes (inferredAdv ca)
            where ca = chgCurrentAdv c

        -- give the possession of one change, from the character to
        -- the recipient named in the change
        give :: Saga -> ( String, ProtoTrait ) -> Saga
        give st (k, p) = case (possession p, gives p) of
            (Just i, Just r) -> resolve st k (name i) (count i) r
            _ -> modChar k (updateCharacterAdv
                        ( addValidation [err] . dropGiveChanges )) st
              where err = ValidationError
                        "Give change without a named possession or a recipient."

        -- look up the possession and the recipient, check that the
        -- gift is possible, and hand it over
        resolve st k nm n r
          | Nothing <- item = giverErr $ "Gives away " ++ nm
                                 ++ " which is not owned."
          | Just _ <- item, n < 1 = giverErr
                        "Give change gives away nothing."
          | Just it <- item, count it < n = giverErr $ "Gives away more copies of "
                        ++ nm ++ " than owned."
          | CharacterKey rk <- r, rk == k = giverErr
                        "A character cannot give a possession to himself."
          | not (isRecipient r st) = giverErr $ "Give change recipient not found: "
                        ++ show r ++ "."
          | Just it <- item = handOver st k it n r
          where item = findPossession k nm st
                giverErr msg = modChar k (updateCharacterAdv
                          ( addValidation [ ValidationError msg ]
                          . dropGiveChanges )) st

        -- the actual transfer:  the giver loses the items and the
        -- recipient acquires them
        handOver st k it n r = modRecipient
                             $ modChar k (updateCharacterAdv
                                 ( addValidation [ Validated $ "Gave " ++ name it
                                       ++ " to " ++ show r ++ "." ]
                                 . addInferredChange
                                     ( defaultPT { possession =
                                           Just it { itemCount = - n } } )
                                 . dropGiveChanges )) st
          where modRecipient = case r of
                  CovenantKey ck -> modCov ck (updateCovenantAdv
                        ( addAcquiredChange it { itemCount = n } ))
                  CharacterKey ck -> modChar ck (giveToCharacter k it { itemCount = n })
                  _ -> id

        -- the recipient character acquires the items through their
        -- current advancement, or through a fresh one recorded for
        -- the season if they have none
        giveToCharacter :: String -> Possession -> Character -> Character
        giveToCharacter gk item c
          | season (chgCurrentAdv c) == t
              = updateCharacterAdv ( addValidation vals
                                   . addInferredChange pt ) c
          | otherwise = c { pastAdvancement = a:pastAdvancement c }
          where pt = defaultPT { possession = Just item }
                vals = [ Validated $ "Received " ++ name item
                         ++ " from " ++ show (CharacterKey gk) ++ "." ]
                a = Adv (defaultAdvancement { advSeason = t })
                        (defaultAdvancement { changes = [pt] })
                        vals

        -- find a possession by name among the traits of a
        -- character;  books are found by their ID or title, and
        -- other items by name
        findPossession :: String -> String -> Saga -> Maybe Possession
        findPossession k nm st = do
            c <- M.lookup k $ characters st
            mhead $ filter (matchItem nm)
                 $ [ x | PossessionTrait x <- traits c ]
                ++ [ i | p <- advChanges c, Just i <- [possession p]
                       , isNothing $ gives p ]
        matchItem nm x = name x == nm
                      || any (bookMatch nm) (bookTexts x)
        bookMatch nm b = bookID b == nm || bookTitle b == nm

        -- is the recipient a character or covenant of the saga?
        isRecipient (CharacterKey k) st = M.member k $ characters st
        isRecipient (CovenantKey k) st = M.member k $ covenants st
        isRecipient _ _ = False

        -- apply a function to one character of the saga
        modChar k f st = st { characters = M.adjust f k $ characters st }
        -- apply a function to one covenant of the saga
        modCov k f st = st { covenants = M.adjust f k $ covenants st }

-- | Remove the give changes from an advancement;  they are
-- replaced by the inferred lose change and must not be applied
-- again as the possession changes they seem to be.
dropGiveChanges :: Augmented Advancement -> Augmented Advancement
dropGiveChanges a = a { explicitAdv = dropPT $ explicitAdv a
                       , inferredAdv = dropPT $ inferredAdv a }
    where dropPT ad = ad { changes = filter (isNothing . gives)
                                  (changes ad) }

-- | Add an inferred change to an advancement.
addInferredChange :: ProtoTrait
                  -> Augmented Advancement -> Augmented Advancement
addInferredChange pt a = a { inferredAdv = (inferredAdv a)
                            { changes = pt:changes (inferredAdv a) } }

-- | Add an acquired possession to the current covenant advancement.
addAcquiredChange :: Possession
                  -> Augmented CovAdvancement -> Augmented CovAdvancement
addAcquiredChange item a = a { inferredAdv = (inferredAdv a)
                              { acquired = item:acquired (inferredAdv a) } }

-- | Infer the yearly finances of every covenant, in Winter.  The
-- income is inferred from the income sources among its possessions,
-- the expenditure from the covenfolk, and the savings change by the
-- difference;  see 'ArM.Covenant.Finances'.
stepFinances :: AdvContext -> Saga -> Saga
stepFinances ctx st
   | isWinter (acSeason ctx) = covenMap cvgFinances ctx st
   | otherwise = st

-- | Harvest the vis of every covenant's vis sources in the season
-- of harvest, adding the yield to the covenant's vis stock of the
-- same Art;  see 'ArM.Covenant.Finances'.
stepVisHarvest :: AdvContext -> Saga -> Saga
stepVisHarvest ctx = covenMap f ctx
  where f ctx' = cvgVisHarvest (theSeason (acSeason ctx'))
        theSeason (SeasonTime s _) = s
        theSeason _ = NoSeason
