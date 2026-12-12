-----------------------------------------------------------------------------
-- |
-- Module      :  Main
-- Copyright   :  (c) 2023: Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
-- 
-- Description :  
--    harm is a command-line interface to character generation for Ars Magica.
--
-- Characters and their advancement are specified in a JSON or YAML format,
-- which is validated and converted to markdown file, showing the state of the
-- characters at different points in time.
--
-- Covenant generation and advancement is also covered.
--
-- This is work in progress, and may features are missing.
--
-- == Implementation
--
-- The `main` function essentially only calls two functions from `ArM.IO`.
-- First `readSaga` to load the saga file and all its constituent files,
-- and the `writeSaga` to process all the advancements and write the resulting
-- character sheets.
--
-- See `ArM.IO` for a description of these two files.
--
-----------------------------------------------------------------------------

module Main (main) where

import System.Environment
import System.Console.GetOpt
import System.Exit ( exitFailure )
import System.IO ( hPutStrLn, stderr )

import ArM.Debug.Time
import ArM.IO

data Options = Options 
  { sagaFile :: Maybe String
} deriving (Show)
defaultOptions :: Options
defaultOptions = Options 
  { sagaFile = Nothing
}


options :: [ OptDescr (Options -> Options) ]
options =
    [ Option ['s']     ["saga"] (ReqArg 
            (\arg opt -> opt { sagaFile = Just arg })
            "FILE") "saga file"
    ]

armcharOpts :: [String] -> IO (Options, [String])
armcharOpts argv =
      case getOpt Permute options argv of
         (o,n,[]  ) -> return (foldl (flip id) defaultOptions o, n)
         (_,_,errs) -> hPutStrLn stderr (concat errs ++ usageInfo header options)
                     >> exitFailure
     where header = "Usage: harm [OPTION...] "

-- | The program will read the given saga file and constituent files and
-- generate all the character and covenant sheets requested by the saga file.
main :: IO ()
main = do 
     putStrLn "Starting: harm ..."
     printTime
     args <- getArgs
     (opt,n) <- armcharOpts args
     if not (null n)
       then hPutStrLn stderr ("Warning: ignoring non-option arguments: " ++ unwords n)
       else return ()

     main' opt

main' :: Options -> IO ()
main' opts = case sagaFile opts of
    Nothing -> hPutStrLn stderr "ERROR: no saga file given.  Use -s FILE."
            >> hPutStrLn stderr (usageInfo "Usage: harm [OPTION...] " options)
            >> exitFailure
    Just fn -> do
       saga <- readSaga fn
       case saga of
          Nothing -> hPutStrLn stderr ("ERROR: could not read saga file: " ++ fn)
                  >> exitFailure
          (Just s1) -> writeSaga s1
