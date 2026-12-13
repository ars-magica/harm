{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Character.InGame
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  In-Game advancement of Character.
--
--
-----------------------------------------------------------------------------
module ArM.Character.InGame (
          initAdvancement
         , noAdvT
         , noAdv
         , prepareAdvancement
         , chgCurrentAdv
         , chgStep
         , chgValidate
         , chgBook
         , addBook
         , chgSQ
         , chgRepeat
         , chgWrite
       ) where

import ArM.Types.Harm
import ArM.Types.Advancement
import ArM.Saga.Context
import ArM.Character.Character
import ArM.Character.Validation
import ArM.Character.Inference
import ArM.Character.Virtues
import ArM.Story
import ArM.Trait
import ArM.Processing
import ArM.GameRules
import ArM.Helper
import Data.KeyPair

import Data.Maybe
import Data.List
import Control.Applicative
import Control.Monad

import ArM.Debug.Trace

-- | Initialise `Character` object for advancement
initAdvancement :: SeasonTime -> Character -> Character
initAdvancement t c = f $ iaHead t c $ futureAdvancement c
     where f Nothing = c
           f (Just (x,xs)) = c { pastAdvancement = x:pastAdvancement c
                               , futureAdvancement = xs 
                               , charTime = t
                               }

-- | Empty augmented advancement object with the given time stamp
noAdvT :: SeasonTime -> Augmented Advancement
noAdvT t = Adv a defaultAdvancement []
   where a = defaultAdvancement { advSeason = t }

-- | Empty augmented advancement object
noAdv :: Augmented Advancement
noAdv = noAdvT NoTime

-- | Take the head off the future advancement if the time is right.
iaHead :: SeasonTime -> Character 
       -> [Advancement]
       -> Maybe (Augmented Advancement,[Advancement])
iaHead _ _ [] = Nothing
iaHead t st (x:xs) | season x == t = Just (prepareAdvancement st x,xs)
                   | otherwise = Nothing

-- | Augment and amend the advancements based on current virtues and flaws.
prepareAdvancement :: Character -> Advancement -> Augmented Advancement
prepareAdvancement c = sortAdvTraits   -- sort inferred traits
                     . addInference c  -- source quality inference

-- | Get the current contracted advancement being processed.
chgCurrentAdv :: Character -> Augmented Advancement
chgCurrentAdv = fromMaybe noAdv . mhead . pastAdvancement

chgStep :: AdvContext -> Character -> Character
chgStep _ ch' = trace trac $ setAdvancement aa ch
   where aa' = chgCurrentAdv ch'
         (aa,ch) = applyAdvancement aa' ch'
         trac = "chgStep" ++ show (name ch) ++ " " ++ show (season aa)

-- | Infer source quality
chgValidate :: AdvContext -> Character -> Character
chgValidate ctx ch = updateCharacterAdv (validate ch) ch
    where validate c = validateXP . inferSQ ctx c

chgBook :: AdvContext -> Character -> Character
chgBook ctx ch = updateCharacterAdv (addBook ctx ch) ch

-- |
-- Find and add books with stats to add to the character advancement.
addBook :: AdvContext -> Character -> Augmented Advancement -> Augmented Advancement
addBook ctx ch aa = addBook' ctx ch aa (mode ca) bkey ikey
    where bs = readsBook ca
          ca = contractAdvancement aa
          bkey = filter isBK bs
          ikey = filter isIK bs
          isBK (BookKey _) = True
          isBK  _ = False
          isIK (ItemKey _) = True
          isIK  _ = False

-- | Auxiliar for `addBook`.
-- Look up possession by possession ID or book ID, adding errors and warnings
-- for inconsistent use. 
addBook' :: AdvContext -> Character
          -> Augmented Advancement 
          -> AdvancementType -> [HarmKey] -> [HarmKey] 
          -> Augmented Advancement 
addBook' _ _ aa Reading [] [] = addValidation val aa
    where val = [ ValidationWarning "No book defined for reading" ]
addBook' ctx ch aa Reading xs [] = addBook2 aa xs item
    where item = join $ fmap (findBook ctx ch) (mhead xs)
addBook' ctx ch aa Reading xs ys = addBook2 aa xs item
    where item = join $ fmap (findBook ctx ch) (mhead ys)
addBook' _ _ aa _ [] [] = aa -- No books - no reading
addBook' _ _ aa _ _ _ = addValidation val aa
    where val = [ ValidationError "Book specified for non-reading season" ]

-- | Find a book in the saga or the character itself.
findBook :: AdvContext -> Character -> HarmKey -> Maybe Possession
findBook ctx c k = ( lookupBook k $ characterPossessions c )
               <|> ( ffmap (lookupBook k) $ memberOfCovenant ctx c )

-- | Apply the function and join, to get rid of nested monads.
ffmap :: Monad m => ( a -> m b ) -> m a -> m b
ffmap f = join . fmap f

-- | Get a character's covenant by looking up the key in the saga.
memberOfCovenant :: AdvContext -> Character -> Maybe Covenant
memberOfCovenant ctx = ffmap g . fmap CovenantKey . memberOf
           where g x = harmLookup x (acSaga ctx)

addBook2 :: Augmented Advancement -> [ HarmKey ] -> Maybe Possession
         -> Augmented Advancement 
addBook2 aa _ Nothing = addValidation val aa
    where val = [ ValidationError "Book not found" ]
addBook2 aa [] (Just item) = g (primaryXPTrait $ explicitAdv aa') 
    where val1 = [ ValidationError "Tome does not contain texts on the given topic." ]
          val2 = [ ValidationError "Cannot determine topic studied." ]
          f Nothing = addValidation val1 aa'
          f (Just y) = setBook y aa'
          g Nothing = addValidation val2 aa'
          g (Just y) = f $ bookByTopic y $ bookTexts item
          aa' = addRequired item aa
addBook2 aa (x:[]) (Just item) = f $ filter ((x==) . harmKey) (bookTexts item)
    where val = [ ValidationError "Tome does not contain the text specified." ]
          f [] = addValidation val aa'
          f (y:_) = setBook y aa'
          aa' = addRequired item aa
addBook2 aa _ _ = addValidation val aa
    where val = [ ValidationError "More than one book text specified." ]

-- ** Convenience functiosn

-- | Find a book by topic from a list
bookByTopic :: TraitKey -> [ Book ] -> Maybe Book
bookByTopic k = mhead . filter (bookHasTopic k)

-- | Check if the book covers a given topic
bookHasTopic :: TraitKey -> Book -> Bool
bookHasTopic k = f . filter ((==k) . topic) . bookStats
     where f [] = False
           f _ = True

-- | Set the `bookRead` field
setBook :: Book -> Augmented Advancement -> Augmented Advancement
setBook y a = a { inferredAdv = (inferredAdv a) { bookRead = Just y } }

-- | Add a required `Possesion` to an advancement
addRequired :: Possession -> Augmented Advancement -> Augmented Advancement
addRequired y a = a { inferredAdv = ia { requires = harmKey y:requires ia } }
   where ia = inferredAdv a

-- | Infer source qualities
chgSQ :: AdvContext -> Character -> Character
chgSQ ctx c = chgSQ' ctx (advancementmode $ chgCurrentAdv c) c

-- | Infer source qualities
chgSQ' :: AdvContext -> String -> Character -> Character
chgSQ' _ "Reading" = updateCharacterAdv readingSQ
chgSQ' ctx "Taught" = updateCharacterAdv (taughtSQ ctx)
chgSQ' _ _ = id

-- | Infer the source quality of a Taught advancement from the
-- teacher [ArM], which is looked up in the saga through the
-- context.  A source quality entered manually is kept, and no
-- inference is made.
taughtSQ :: AdvContext -> Augmented Advancement -> Augmented Advancement
taughtSQ ctx aa
    | isJust msrc = aa
    | otherwise = f (teacher ad)
    where ad = contractAdvancement aa
          msrc = sourceQuality ad
          setSQ q = aa { inferredAdv = (inferredAdv aa) { sourceQuality = Just q } }
          f Nothing = addValidation
              [ ValidationWarning "No teacher for taught season." ] aa
          f (Just k) = g (lookupCharacter k ctx) k
          g Nothing k = addValidation
              [ ValidationError $ "Teacher not found: " ++ show k ] aa
          g (Just t) _ = addValidation
              [ Validated $ "Taught by " ++ name t
                  ++ " (SQ " ++ show q ++ ")." ] $ setSQ q
             where q = teacherSQcalc t

-- | Check and update source qualities for reading
--
-- May need to
-- 1. deduce topic studied from book
-- 2. deduce SQ from book
-- 3. validate SQ against book
-- 4. validate topic against book
--
-- Not supported at the moment
-- 1. Multiple topics studied
readingSQ :: Augmented Advancement -> Augmented Advancement 
readingSQ aa = readingSQ1 bk aa
    where bk = bookRead $ contractAdvancement aa

-- | Adds warning if no book is specified or continues to `readingSQ2` if it is.
readingSQ1 :: Maybe Book -> Augmented Advancement -> Augmented Advancement 
readingSQ1 Nothing aa = addValidation val aa
    where val = [ ValidationWarning $ "No book for reading season" ]
readingSQ1 (Just bk) aa = readingSQ2 pt (bookStats bk) aa
    where pt = primaryXPProtoTrait $ explicitAdv aa

-- | Check if there are bookstats and a trait being learnt.
-- 1. If there are no book stats, a warning is returned.
-- 2. If there is not trait being learnt, it continues to `readingSQaddPT`,
--    adding a warning if there are more than one set of book stats.
-- 3. If there is a trait to learn, it continues to `readingSQstat`
readingSQ2 :: Maybe ProtoTrait -> [BookStats] -> Augmented Advancement 
           -> Augmented Advancement 
readingSQ2 _ [] = addValidation val
    where val = [ ValidationWarning $ "Book has no stats" ]

readingSQ2 Nothing (x:[]) = readingSQaddPT x
readingSQ2 Nothing (x:_) = readingSQaddPT x . addValidation val
    where val = [ ValidationWarning $ "Book has several book stats; using the first one." ]
readingSQ2 (Just pt) xs = readingSQstat pt xs

-- | Identify correct book stats for the trait being learnt
readingSQstat :: ProtoTrait -> [BookStats] -> Augmented Advancement 
           -> Augmented Advancement 
readingSQstat pt xs = trace ("readingSQstat "++show (stat,show $ protoTrait pt,
                            (fmap show $ fmap topic $ mhead xs)))
                    $ trace (show $ mhead xs)
                    $ f stat
    where stat = find ( (==protoTrait pt) . topic ) xs
          f Nothing = addValidation val
          f (Just bk) = readingSQ4 bk
          val = [ ValidationError $ "Book does not cover the topic " ++ show (protoTrait pt) ]

-- | Check a manually entered source quality against the quality of
-- the book.  A mismatch is reported as a validation error; the
-- source quality is kept as entered.
checkSQ :: BookStats -> Augmented Advancement -> Augmented Advancement
checkSQ b aa = case (sourceQuality ad, quality b) of
          (Just sq, Just q) | sq /= q -> addValidation [ val sq q ] aa
          _ -> aa
    where ad = contractAdvancement aa
          val sq q = ValidationError
                   $ "Source quality " ++ showNum sq
                   ++ " does not match the book quality " ++ showNum q ++ "."

-- | Infer source quality from book stats, unless the user has
-- entered a source quality manually; a manually entered source
-- quality is checked against the book by 'checkSQ'.
readingSQ4 :: BookStats -> Augmented Advancement -> Augmented Advancement 
readingSQ4 b aa
    | isJust msrc = checkSQ b aa
    | otherwise = aa { inferredAdv = f $ inferredAdv aa }
    where msrc = sourceQuality $ contractAdvancement aa
          f x = x { sourceQuality = quality b } 

-- | Infer `ProtoTrait` for learning from book stats.
readingSQaddPT :: BookStats -> Augmented Advancement -> Augmented Advancement 
readingSQaddPT bk aa = checkSQ bk $ aa { inferredAdv = ia { changes = pt:changes ia } }
    where pt = defaultPT { protoTrait = topic bk }
          ia = inferredAdv aa
          
-- | Check whether the character rereads a tractatus.
--
-- A tractatus can be read only a limited number of times.  The
-- 'reread' count of the book stats is the number of tractatus the
-- text counts as [ArM], so the text can be read that many times.
-- Reading it more often is reported as a validation error.  Summae
-- can be reread freely and are not checked.
chgRepeat :: AdvContext -> Character -> Character
chgRepeat _ ch = f bk ch
     where f Nothing = id
           f (Just b) | isTractatus b && readings b >= allowance b
                         = addCharacterValidation (val b)
                      | otherwise = id
           -- number of times the character has read the text before
           readings b = length $ filter (== harmKey b) $ map harmKey bs
           -- number of readings the text allows
           allowance b = maybe 1 reread $ mhead $ bookStats b
           val b = [ ValidationError $ "Rereading tractatus: " ++ name b ]
           bk = bookRead $ contractAdvancement $ chgCurrentAdv ch
           bs = chgBooksRead ch


-- | List of books that the character has read, with possible repetitions.
chgBooksRead :: Character -> [ Book ]
chgBooksRead = filterNothing . map ( bookRead . contractAdvancement ) 
             . mtail . pastAdvancement


-- | Create new books when the character copies or writes one [ArM].
--
-- Copying a tractatus carefully, and writing a tractatus, takes one
-- season.  The advancement names the text copied with 'copies' and
-- the text written with 'writes'.  The new book becomes a possession
-- of the character, ready to be read or given to the covenant.
--
-- A careful copy has the same stats as the original, including the
-- source quality, and the copyist is recorded as the creator of the
-- copy.  A written tractatus has quality equal to the author's
-- Communication + 6, unless a quality is entered manually.
--
-- Books that take more than one season to produce are rejected:
-- a summa cannot be written in one season, and a summa can be
-- copied in one season only if the 6 + Profession: Scribe points of
-- a season's careful work cover its level.  The author of a
-- tractatus needs a score of at least 2 in an Ability or 5 in an
-- Art [ArM].
chgWrite :: AdvContext -> Character -> Character
chgWrite ctx ch = updateCharacterAdv (createBook ctx ch) ch

-- | Auxiliar for 'chgWrite', dispatching on the book activity of
-- the advancement.
createBook :: AdvContext -> Character
           -> Augmented Advancement -> Augmented Advancement
createBook ctx ch aa = f (mode ad) (copies ad) (writes ad)
    where ad = contractAdvancement aa
          f _ (Just _) (Just _) = addValidation
              [ ValidationError "Cannot copy and write a book in the same season." ] aa
          f m (Just k) Nothing | isCopying m = copyBook ctx ch k aa
                              | otherwise = addValidation
                  [ ValidationError "Book copied in a season that is not spent copying." ] aa
          f m Nothing (Just b) | isAuthoring m = writeBook ch b aa
                              | otherwise = addValidation
                  [ ValidationError "Book written in a season that is not spent authoring." ] aa
          f m Nothing Nothing | isCopying m = addValidation
                  [ ValidationError "Copying season with no book to copy." ] aa
                             | isAuthoring m = addValidation
                  [ ValidationError "Authoring season with no book written." ] aa
                             | otherwise = aa

-- | Is the season spent copying a book?
isCopying :: AdvancementType -> Bool
isCopying (Exposure Copying) = True
isCopying _ = False

-- | Is the season spent authoring a book?
isAuthoring :: AdvancementType -> Bool
isAuthoring (Exposure Authoring) = True
isAuthoring _ = False

-- | Create a copy of the book given by the key, if it is accessible
-- to the character; see 'chgWrite'.
copyBook :: AdvContext -> Character -> HarmKey
         -> Augmented Advancement -> Augmented Advancement
copyBook ctx ch k aa = maybe notfound found (findBook ctx ch k)
    where notfound = addValidation
              [ ValidationError $ "Book to copy not found: " ++ show k ] aa
          found p = maybe notbook isbook
                     $ mhead $ filter ((==k) . harmKey) $ bookTexts p
          notbook = addValidation
              [ ValidationError $ "Item to copy is not a book: " ++ show k ] aa
          isbook b | copyable ch b = ok $ mkCopy b
                   | otherwise = addValidation
                        [ ValidationError $ "Copying " ++ name b
                          ++ " takes more than one season." ] aa
          mkCopy b = b { bookAuthor = name ch, bookDate = season aa }
          ok b = addValidation [ Validated $ "Copied " ++ name b ]
               $ deliverBook ch (keepsBook aa) b aa

-- | Can the book be copied in a single season by the character?
-- Copying a tractatus carefully takes one season [ArM].  Copying a
-- summa carefully accumulates 6 + Profession: Scribe points per
-- season against the level of an Art summa, or five times the level
-- of an Ability summa.
copyable :: Character -> Book -> Bool
copyable ch b = maybe True f (mhead $ bookStats b)
    where f st = case (bookLevel st, topic st) of
              (Nothing, _) -> True
              (Just l, ArtKey _) -> l <= cap
              (Just l, _) -> 5*l <= cap
          cap = 6 + fst (sheetAbilityScore ch (AbilityKey "Profession: Scribe"))

-- | Create the book the character writes; see 'chgWrite'.
writeBook :: Character -> Book
          -> Augmented Advancement -> Augmented Advancement
writeBook ch b aa
    | null st = addValidation
        [ ValidationError "Book written has no stats." ] aa
    | any (isJust . bookLevel) st = addValidation
        [ ValidationError "Writing a summa takes more than one season." ] aa
    | not (null badTopics) = addValidation
        [ ValidationError $ "Insufficient skill to write a tractatus on "
          ++ intercalate ", " (map show badTopics) ++ "." ] aa
    | otherwise = ok b'
    where st = bookStats b
          -- the book, completed by the pipeline
          b' = (b { bookID = newID, bookAuthor = name ch
                  , bookDate = season aa })
               { bookStats = map fillQ st }
          newID | null wid || wid == "No ID" = bookKeySource b
                | otherwise = wid
          wid = bookID b
          -- quality of a tractatus: the author's Communication + 6
          q = sheetCharacteristicScore ch (CharacteristicKey "Com") + 6
          fillQ s | isJust (quality s) = s
                  | otherwise = s { quality = Just q }
          -- the author needs score 2+ in an Ability or 5+ in an Art
          okTopic s = case topic s of
              AbilityKey _ -> fst (sheetAbilityScore ch (topic s)) >= 2
              ArtKey _ -> sheetArtScore ch (topic s) >= 5
              _ -> True
          badTopics = [ topic s | s <- st, not (okTopic s) ]
          ok x = addValidation
              [ Validated $ "Wrote " ++ name x ++ msg ]
              $ deliverBook ch (keepsBook aa) x aa
          msg | any (isNothing . quality) st = " (SQ " ++ show q ++ ")."
              | otherwise = "."

-- | Add the book as an inferred possession change, so that it is
-- applied with the other trait changes of the season.
addBookPT :: Book -> Augmented Advancement -> Augmented Advancement
addBookPT b = addInferredPT $ defaultPT { possession = Just $ wrapBook b }

-- | Add an inferred trait change to the advancement.
addInferredPT :: ProtoTrait -> Augmented Advancement -> Augmented Advancement
addInferredPT pt aa = aa { inferredAdv = ia { changes = pt:changes ia } }
    where ia = inferredAdv aa

-- | Does the author keep a book created in this advancement?  This is
-- the `keep` option on the advancement;  books created by copying or
-- writing go to the covenant library by default.
keepsBook :: Augmented Advancement -> Bool
keepsBook = (== Just True) . keep . contractAdvancement

-- | Deliver a book created by the character.  By default it goes to
-- the library of the character's covenant:  the character acquires it
-- and gives it away in one, so that the transfer step hands it over
-- to the covenant.  The `keep` option on the advancement keeps the
-- book with the author instead, and an author without a covenant
-- keeps it with a warning.
deliverBook :: Character -> Bool -> Book
            -> Augmented Advancement -> Augmented Advancement
deliverBook _ True b aa = addBookPT b aa
deliverBook ch False b aa = case CovenantKey <$> memberOf ch of
    Just ck -> addInferredPT (givePT ck) $ addBookPT b aa
    Nothing -> addValidation
        [ ValidationWarning $ "No covenant to receive " ++ name b
          ++ "; kept with the author." ] $ addBookPT b aa
    where givePT ck = defaultPT { possession = Just $ wrapBook b
                                , gives = Just ck }


-- | Infer source quality.
--
-- This includes
-- 1. BonusSQ from virtues and flaws, calculated by 'vfBonusSQ'.
-- 2. Exposure SQ calculated by 'getSQ'.
--
-- Source quality from reading is calculated during book management,
-- and source quality for being taught is inferred from the teacher
-- by 'taughtSQ'.  A source quality already inferred by an earlier
-- step is kept when this function has none to add.
--
-- Source quality for an adventure is inferred from the covenant of
-- the character by 'adventureSQ'.
inferSQ :: AdvContext -> Character -> Augmented Advancement
        -> Augmented Advancement
inferSQ ctx cs ad = ad' { inferredAdv = aa { sourceQuality = sq `mplus` sourceQuality aa
                                           , bonusSQ = vfBonusSQ vf ad } }
        where vf = vfList cs
              ad' = adventureSQ ctx cs ad
              aa = inferredAdv ad'
              (sq,_) = getSQ ad

-- | Infer the source quality of an Adventure advancement from the
-- covenant of the character.  The covenant can define a default
-- adventure SQ in the data block of its concept; see
-- 'covAdventureSQ'.
--
-- A source quality entered manually, or already inferred by an
-- earlier step, is kept, and no inference is made.
adventureSQ :: AdvContext -> Character -> Augmented Advancement
            -> Augmented Advancement
adventureSQ ctx ch ad
    | advMode ad /= Adventure = ad
    | isJust $ advSQ ad = ad
    | otherwise = f (memberOfCovenant ctx ch)
    where f Nothing = addValidation
              [ ValidationWarning "No covenant to infer adventure SQ from." ] ad
          f (Just cov) = case covAdventureSQ cov of
              Nothing -> addValidation
                  [ ValidationWarning $ "No default adventure SQ for "
                    ++ name cov ++ "." ] ad
              Just q -> addValidation
                  [ Validated $ "Adventure SQ " ++ show q
                    ++ " from " ++ name cov ++ "." ]
                  $ ad { inferredAdv = (inferredAdv ad) { sourceQuality = Just q } }

-- | The default source quality for adventures defined by the
-- covenant, if any.  The covenant defines it in the data block of
-- its concept:
--
-- > concept:
-- >   data:
-- >     Adventure SQ: 15
covAdventureSQ :: Covenant -> Maybe XPType
covAdventureSQ = f . covData . covenantConcept
    where f (KeyPairList xs) = mhead [ v | KeyPair k (IntValue v) <- xs
                                    , k == "Adventure SQ" ]

-- | Get source quality.  Auxiliary for `inferSQ`.
getSQ :: Augmented Advancement -> (Maybe XPType,Maybe Int)
getSQ a | isExposure a = (Just 2,Nothing)
        | (mode $ explicitAdv a) == Practice 
          && (isNothing $ sourceQuality $ explicitAdv a)
          = (Just 4,Nothing)
        | otherwise = (Nothing,Nothing)
