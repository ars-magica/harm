-- |
-- Module      :  ArM.IO.Write
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Functions to write character and covenant sheets.
--
-- This module is an internal module used by `ArM.IO`.
--
-- The functions in this module generally take a filename (String)
-- and returns a Maybe object by attempting to parse the relevant 
-- file.

module ArM.IO.Write (
          writeListH
         , writeList
         , writeSagaStates
         , writeSagaAnnals
         , writeLibraryPages
         , writeImages
         , writeStylesheet
         , writeBibliography
       ) where

import System.Directory
import System.FilePath
import System.IO as IO -- for file IO
import qualified Data.ByteString as BS

import ArM.Markdown
import ArM.Sheet
import ArM.Types.Harm
import ArM.Story
import ArM.Saga


-- | Open an output file with LF line endings on every platform.
-- A text mode handle translates newlines to the platform convention,
-- CRLF on Windows, which would break the byte-wise golden file
-- tests and make the output platform dependent.
openOutputFile :: FilePath -> IO Handle
openOutputFile fn = do
    h <- openFile fn WriteMode
    hSetNewlineMode h noNewlineTranslation
    return h

-- | Write charactersheets in MarkDown
-- File name is derived from the character name.
-- Each character/covenant is rendered by `printSheetMD`.
writeObjects :: (HarmObject h, HOutput h) 
             => String  -- ^ Directory for the output files
             -> Saga    -- ^ Saga whose objects are written
             -> [ h ]   -- ^ List of objects to write
             -> IO ()
writeObjects dir saga cs = mapM (putStrLn . fn) cs >> mapM wf cs >> return ()
         where wf c = putStrLn ("[writeObjects] "++fn c)
                    >> openOutputFile (fn c)
                    >>= writeSheetH saga c
               fn c = dir </> stateName c <.> ".md"

-- | Write a list of strings to a file handle
writeListH :: Handle -> [ String ] -> IO ()
writeListH = mapM_ . IO.hPutStrLn

-- | Write a list of strings to a file
writeList :: FilePath -> [ String ] -> IO ()
writeList fn xs = IO.withFile fn IO.WriteMode $ \h ->
    hSetNewlineMode h noNewlineTranslation >> writeListH h xs

-- | Write charactersheet and frontmatter to handle
-- The handle is closed when the sheet is complete.
writeSheetH :: (HarmObject h, HOutput h) => Saga -> h -> Handle -> IO ()
writeSheetH saga cs h = writeListH h (frontmatter cs)
                     >> writeListH h (printSheetMD saga cs)
                     >> IO.hClose h


-- | Write the sheets for the current season. 
writeSagaState :: Saga -> IO ()
writeSagaState saga = 
   putStrLn ("[writeSagaState] "++dir) >>
   createDirectoryIfMissing True dir >>
   writeList (dir </> "index.md") (sagaStateMD saga) >>
   putStrLn ("[writeSagaState] "++dir++" (Characters)") >>
   writeObjects dir saga (characterList saga) >>
   putStrLn "[writeSagaState] Covenants" >>
   writeObjects dir saga (covenantList saga) >>
   putStrLn "[writeSagaState] Libraries" >>
   writeObjects dir saga (map getLibrary $ covenantList saga)
       where dir = rootDir saga ++ fn ++ "/"
             fn = showKey saga

-- | Write the sheets for each season recorded. 
writeSagaStates :: [Saga] -> IO ()
writeSagaStates [] = return ()
writeSagaStates (x:xs) = putStrLn "[writeSagaStates]" 
                      >> writeSagaState x >> writeSagaStates xs

-- | Write the annals, which summarise the events per season.
writeSagaAnnals :: Saga -> IO ()
writeSagaAnnals saga = writeList fn $ ann saga
    where fn = rootDir saga ++ "/0001_Annals.md"
          ann = ("# Annals":) . concatMap printMD . sagaAnnals 

-- | Copy the hand-written library pages listed in the saga file to
-- the @Library@ subdirectory of the output directory.
-- The files are copied verbatim; each is one page of the book.
writeLibraryPages :: Saga -> IO ()
writeLibraryPages saga = do
    createDirectoryIfMissing True dir
    mapM_ cp files
    where
       dir = rootDir saga </> "Library"
       files = libraryFiles $ sagaFile saga
       cp fn = do
           ok <- doesFileExist fn
           if ok
             then BS.readFile fn >>= BS.writeFile (dir </> takeFileName fn)
             else putStrLn ("ERROR [writeLibraryPages] No such file: " ++ fn)


-- | Copy the bibliography files listed in the saga file to the
-- root of the book project, where MyST finds them.  The pages cite
-- the entries with the usual citation syntax, and the generated
-- myst.yml registers the files with the book.
writeBibliography :: Saga -> IO ()
writeBibliography saga = mapM_ cp files
  where
    files = bibliographyFiles $ sagaFile saga
    dir = rootDir saga
    cp fn = do
        ok <- doesFileExist fn
        if ok
          then BS.readFile fn >>= BS.writeFile (dir </> takeFileName fn)
          else putStrLn ("ERROR [writeBibliography] No such file: " ++ fn)


-- | Copy the portraits of the characters into the images
-- subdirectory of the output directory, so that the book project
-- is self-contained and the images ship with the pages.  The
-- image directory of the saga file gives the address of the
-- images on the pages;  the image source names the directory
-- where the image files are found.  Nothing is copied when the
-- saga file names no image source.
writeImages :: Saga -> IO ()
writeImages saga = maybe (return ()) copy $ imageSource $ sagaFile saga
  where
    dir = rootDir saga </> "images"
    portraits = [ p | c <- characterList saga
                    , Just p <- [ portrait $ concept c ] ]
    copy srcdir = do
        createDirectoryIfMissing True dir
        mapM_ (cp srcdir) portraits
    cp srcdir p = do
        ok <- doesFileExist fn
        if ok
          then BS.readFile fn >>= BS.writeFile (dir </> p)
          else putStrLn ("ERROR [writeImages] No such file: " ++ fn)
      where fn = srcdir </> p


-- | Write the style sheet of the book project into the output
-- directory, where the generated 'myst.yml' registers it with MyST
-- through the @site.options.style@ key.  The style sheet styles the
-- markup which harm itself generates, presently the @portrait@
-- class of the character portraits, and it can be replaced through
-- the @myst@ key of the saga file.
writeStylesheet :: Saga -> IO ()
writeStylesheet saga = writeList fn stylesheet
  where fn = rootDir saga </> "styles.css"

-- | The style sheet shipped with the book project.
--
-- The portraits are rendered as MyST images with the class
-- @portrait@ and a width of 40%;  see "ArM.Markdown.Character".
-- The style sheet floats them in the running text.  MyST centres
-- block images with automatic margins, and automatic margins of a
-- floated element collapse to zero, so the margins are repeated
-- here with @!important@ to keep a gap between the portrait and
-- the text around it.
stylesheet :: [ String ]
stylesheet =
    [ "/* Style sheet for the book generated by harm."
    , " * (See ArM.IO.Write.writeStylesheet.)"
    , " *"
    , " * The portrait of a character is a MyST image with the class"
    , " * `portrait` and a width of 40%.  The style sheet floats it in"
    , " * the running text.  MyST centres block images with automatic"
    , " * margins, which collapse to zero on a floated element, so the"
    , " * margins are given here with !important to keep a gap between"
    , " * the portrait and the surrounding text."
    , " */"
    , "img.portrait {"
    , "  float: right;"
    , "  margin: 0 0 1rem 1.5rem !important;"
    , "}"
    ]


