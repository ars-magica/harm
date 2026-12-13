{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Types.Harm.Saga
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Saga type with references to constituent files and objects.
--
--
-----------------------------------------------------------------------------
module ArM.Types.Harm.Saga ( Saga(..)
                    , SagaFile(..)
                    , MystConfig(..)
                    , rootDir
                    , stateSeasons
                    , advSeasons
                    ) where


import ArM.Helper
import Data.Maybe 
import Data.List 
import Data.Aeson
import Data.Aeson.Extra ( parseCollapsedList )
import Data.Aeson.Types (Parser)
import Data.Aeson.Key (fromString)
import GHC.Generics
import qualified Data.Map as M

import ArM.Story
import ArM.Types.Harm.Covenant
import ArM.Types.Harm.Character
import ArM.Types.Myst
import ArM.DB

-- |
-- = Saga type

-- | A Saga as it is processed in memory.
-- The Saga object includes covenant and character objects.
-- Multiple files have to be loaded to generate a Saga object from a `SagaFile`.
data Saga = Saga 
         { sagaFile :: SagaFile
         , imagePath :: Maybe String
         , seasonTime :: SeasonTime
         , covenants :: M.Map String Covenant
         , characters :: M.Map String Character
         , spells :: SpellDB
         , weaponsDB :: WeaponDB
         , armourDB :: ArmourDB
         , books :: BookDB
       }  deriving (Eq)

-- | Return root directory, as stored in the `SagaFile` object.
rootDir :: Saga -> String
rootDir = fromMaybe "" . rootDirectory . sagaFile

-- | Get the seasons for which character states should be generated.
-- The seasons are listed chronologically with the latest season first.
stateSeasons :: Saga -> [ SeasonTime ]
stateSeasons = reverse . (GameStart:) . seasons . sagaFile

-- | List of the last season of advancement for each state output.
advSeasons :: Saga -> [SeasonTime]
advSeasons = map seasonPrev . sort . seasons . sagaFile 

instance Show Saga where
   show saga = "Saga: " ++ name saga

instance Timed Saga where
    season = seasonTime 

instance HarmObject Saga where
    stateName s = name s ++ " - " ++ (show $ season s)

-- ** SagaFile object

-- | A Saga as it is stored on file.
-- The main purpose here is to identify all the files used for characters and
-- other data in the saga.
--
-- The optional @libraryFiles@ key lists hand-written pages describing
-- library books; they are copied to the @Library@ subdirectory of the
-- output and included in the table of contents of the generated
-- 'myst.yml' file.
--
-- The databases are read from the files listed under @spellFiles@,
-- @weaponFiles@, @armourFiles@, and @bookFiles@.  The singular keys
-- @spellFile@, @weaponFile@, and @armourFile@ are accepted for a
-- single file, and are the default when no list is given.
--
-- The optional @myst@ key provides configuration for the 'myst.yml'
-- file which is written for Jupyter Book v2; see "ArM.Types.Myst".
data SagaFile = SagaFile 
         { title :: String
         , seasons :: [ SeasonTime ]
         , currentSeason :: SeasonTime
         , rootDirectory :: Maybe String
         , sagaComment :: [String]
         , sagaNarrative :: [String]
         , covenantFiles :: [String]
         , characterFiles :: [String]
         , imageDir :: Maybe String
         , imageSource :: Maybe String
         , spellFiles :: [ String ]
         , weaponFiles :: [ String ]
         , armourFiles :: [ String ]
         , bookFiles :: [ String ]
         , libraryFiles :: [ String ]
         , bibliographyFiles :: [ String ]
         , mystConfig :: Maybe MystConfig
       }  deriving (Eq,Generic,Show)

instance ToJSON SagaFile where
    toJSON x = objectOmitting $
        [ Just ("title" .= title x)
        , Just ("seasons" .= seasons x)
        , pairIf (currentSeason x /= NoTime) "currentSeason" (currentSeason x)
        , Just ("rootDirectory" .= rootDirectory x)
        , pairIf (not (null (sagaComment x))) "comment" (sagaComment x)
        , pairIf (not (null (sagaNarrative x))) "description" (sagaNarrative x)
        , pairIf (not (null (covenantFiles x))) "covenantFiles" (covenantFiles x)
        , pairIf (not (null (characterFiles x))) "characterFiles" (characterFiles x)
        , Just ("imageDir" .= imageDir x)
        , Just ("imageSource" .= imageSource x)
        , pairIf (not (null (spellFiles x))) "spellFiles" (spellFiles x)
        , pairIf (not (null (weaponFiles x))) "weaponFiles" (weaponFiles x)
        , pairIf (not (null (armourFiles x))) "armourFiles" (armourFiles x)
        , pairIf (not (null (bookFiles x))) "bookFiles" (bookFiles x)
        , pairIf (not (null (libraryFiles x))) "libraryFiles" (libraryFiles x)
        , pairIf (not (null (bibliographyFiles x))) "bibliographyFiles"
                (bibliographyFiles x)
        , Just ("myst" .= mystConfig x)
        ]
instance FromJSON SagaFile where
    parseJSON = withObject "SagaFile" $ \v -> SagaFile
       <$> v .: "title"
       <*> v .:? "seasons" .!= []
       <*> v .:? "currentSeason" .!= NoTime
       <*> v .:? "rootDirectory" 
       <*> v `parseCollapsedList` "comment"
       <*> v `parseCollapsedList` "description"
       <*> v .:? "covenantFiles" .!= []
       <*> v .:? "characterFiles" .!= []
       <*> v .:? "imageDir"
       <*> v .:? "imageSource"
       <*> fileLists v "spellFile" "spellFiles" [ "spells.yaml" ]
       <*> fileLists v "weaponFile" "weaponFiles" [ "weapons.yaml" ]
       <*> fileLists v "armourFile" "armourFiles" [ "armour.yaml" ]
       <*> fileLists v "bookFile" "bookFiles" []
       <*> v .:? "libraryFiles" .!= []
       <*> v .:? "bibliographyFiles" .!= []
       <*> v .:? "myst"

-- | Read a list of file names from the given singular and plural
-- keys.  If neither is present, the default is used.
fileLists :: Object           -- ^ the saga file object
          -> String           -- ^ singular key
          -> String           -- ^ plural key
          -> [ String ]       -- ^ default
          -> Parser [ String ]
fileLists v s p def = do
    x <- fmap (maybe [] pure) (v .:? fromString s)
    y <- v .:? fromString p .!= []
    return (if null x && null y then def else x ++ y)

instance StoryObject SagaFile where
   name = title
   setName n x = x { title = n }
   narrative = sagaNarrative
   comment = sagaComment
   addNarrative s x = x { sagaNarrative = s:sagaNarrative x }
   addComment s x = x { sagaComment = s:sagaComment x }

instance StoryObject Saga where
   name = name . sagaFile
   setName n s = s { sagaFile = setName n $ sagaFile s }
   narrative = narrative . sagaFile
   comment = comment . sagaFile
   addNarrative s x = x { sagaFile = addNarrative s $ sagaFile x }
   addComment s x = x { sagaFile = addComment s $ sagaFile x }
