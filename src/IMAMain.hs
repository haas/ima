{-# OPTIONS_GHC -Wall                    #-}
module Main where

import System.Console.ParseArgs
import IMA.InnerMetricalAnalysis         -- ( getSpectralWeight, Time (..) SWeight (..), Options (..), Period (..) )
import Data.Maybe                        ( catMaybes, fromJust )
import Data.List                         ( nub )
import Data.ByteString.Lazy.Char8  as BL ( split, readInt, readFile )

import System.IO                         ( openFile, hPrint, hClose )
-- import Control.Concurrent.ParallelIO  ( stopGlobalPool )
--------------------------------------------------------------------------------
-- Commandline argument parsing
--------------------------------------------------------------------------------
data MyArgs = Mode | OutFile | InputFile | IMAP | IMAL
                  deriving (Eq, Ord, Show)

myArgs :: [Arg MyArgs]
myArgs = [
           Arg { argIndex = Mode,
                 argAbbr  = Just 'm',
                 argName  = Just "mode",
                 argData  = argDataRequired "mode" ArgtypeString,
                 argDesc  = "The operation mode (ga-rot|test|ima|profile|\n" ++
   "                              store-prof|select-bin|csv-prof|train-rot)"
               }
        ,  Arg { argIndex = OutFile,
                 argAbbr  = Just 'o',
                 argName  = Just "out",
                 argData  = argDataDefaulted "filepath" ArgtypeString "out.csv",
                 argDesc  = "Output file for writing CSV data"
               } 
         , Arg { argIndex = InputFile,
                 argAbbr  = Just 'f',
                 argName  = Just "file",
                 argData  = argDataOptional "filepath" ArgtypeString,
                 argDesc  = "Input file midi file to analyse"
               }
         , Arg { argIndex = IMAP,
                 argAbbr  = Just 'p',
                 argName  = Just "p",
                 argData  = argDataDefaulted "integer" ArgtypeInt 2,
                 argDesc  = "controls the influence of the length a local meter"
               }
         , Arg { argIndex = IMAL,
                 argAbbr  = Just 'l',
                 argName  = Just "l",
                 argData  = argDataOptional "integer" ArgtypeInt,
                 argDesc  = "maximum length of a period"
               }         
         ]

data Mode = Spectral | Metrical | Both
         
main :: IO ()
main = 
  do arg <- parseArgsIO ArgsComplete myArgs
     -- check whether we have a usable mode
     let ops = Options 1 (fmap Period $ getArg arg IMAL) (fromJust $ getArg arg IMAP)
         mode = case (getRequiredArg arg Mode) of
                  "spectral" -> \h -> mapM_ (hPrint h . sweight . snd) . getSpectralWeight ops 
                  "metrical" -> \h -> mapM_ (hPrint h . mweight ) . getMetricWeight ops 
                  -- "both"   -> undefined
                  m          -> usageError arg ("unrecognised mode: " ++ m)
              
         -- get parameters
         inf = getRequiredArg arg InputFile :: FilePath
         out = getRequiredArg arg OutFile   :: FilePath
         
     
     -- print ops
     
     h <- openFile out WriteMode 
     parseOnsets inf >>= mode h . map Time
     hClose h
     
parseOnsets :: FilePath -> IO [Int]
parseOnsets fp =   BL.readFile fp 
               >>= return . nub . catMaybes . map (fmap fst . readInt) . split '\n'
