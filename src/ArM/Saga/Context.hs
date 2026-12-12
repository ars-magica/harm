-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Saga.Context
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  The context of an advancement step.
--
-- In-game advancement is interdependent: a character's advancement
-- may depend on the state of other characters and covenants, at the
-- season being advanced as well as at any earlier season.  The
-- 'AdvContext' object makes this access explicit: every step of
-- the advancement pipeline receives the same context, comprising
--
-- + the season being computed ('acSeason');
-- + the state of the saga as it stands in this step ('acSaga');
-- + the states of every season already computed ('acPast').
--
-- A step can therefore look up any character or covenant, at the
-- current or any earlier season, through the queries in this
-- module.  Steps that need no context ignore it; when new
-- dependencies are added, the signature of the step does not
-- change.
--
-- Seasons that have not been computed yet cannot be queried;
-- 'characterAt' and 'covenantAt' return 'Nothing' for them.
--
-----------------------------------------------------------------------------
module ArM.Saga.Context (
          AdvContext(..)
         , SagaHistory
         -- * Queries on the current state
         , lookupCharacter
         , lookupCovenant
         -- * Queries on any season
         , characterAt
         , covenantAt
         -- * Queries on a saga state
         , lookupCharacters
         , covenFolk
       ) where

import qualified Data.Map as M

import ArM.Helper ( filterNothing )
import ArM.Story
import ArM.Types.Harm

-- | The state of a saga at each season that has been computed,
-- keyed by season.
type SagaHistory = M.Map SeasonTime Saga

-- | The context in which one advancement step is computed: the
-- season, the state of the saga as updated by the preceding steps,
-- and the states of the completed seasons.
data AdvContext = AdvContext
     { acSeason :: SeasonTime    -- ^ the season being computed
     , acSaga :: Saga            -- ^ the saga state in this step
     , acPast :: SagaHistory     -- ^ states of the completed seasons
     }

-- | A character in the current state of the saga.
lookupCharacter :: HarmKey -> AdvContext -> Maybe Character
lookupCharacter k = harmLookup k . acSaga

-- | A covenant in the current state of the saga.
lookupCovenant :: HarmKey -> AdvContext -> Maybe Covenant
lookupCovenant k = harmLookup k . acSaga

-- | The character with the given key at the given season, if that
-- season has been computed.  The season being computed is included,
-- in its current, partially advanced state.
characterAt :: SeasonTime -> HarmKey -> AdvContext -> Maybe Character
characterAt t k ctx
   | t == acSeason ctx = lookupCharacter k ctx
   | otherwise = M.lookup t (acPast ctx) >>= harmLookup k

-- | The covenant with the given key at the given season, if that
-- season has been computed.  The season being computed is included,
-- in its current, partially advanced state.
covenantAt :: SeasonTime -> HarmKey -> AdvContext -> Maybe Covenant
covenantAt t k ctx
   | t == acSeason ctx = lookupCovenant k ctx
   | otherwise = M.lookup t (acPast ctx) >>= harmLookup k

-- | The characters for a list of keys, from the given saga state.
lookupCharacters :: Saga -> [ HarmKey ] -> [ Character ]
lookupCharacters saga = filterNothing . map ( \ k -> harmLookup k saga )

-- | The covenfolk of a covenant, as `Character` objects, from the
-- given saga state.
covenFolk :: Saga -> Covenant -> [ Character ]
covenFolk saga = lookupCharacters saga . covenFolkID
