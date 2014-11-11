{-# OPTIONS_GHC -Wall                    #-}
module Main (main) where

import System.Console.ParseArgs
import Data.Maybe                     ( catMaybes )

import ZMidi.Score.Datatypes
import ZMidi.Score.Quantise           ( QBins (..) )
import ZMidi.IO.Common                ( mapDir_, mapDir, foldrDir, readQMidiScore )
import ZMidi.IO.IMA                   
import ZMidi.IMA.SelectProfBins       ( selectQBins )
import ZMidi.IMA.Rotations            ( Rotations )
import ZMidi.IMA.RNSWMatch            ( toRotations )
import ZMidi.IMA.GTInfo               ( GTInfo, maybeReadGT )
import ZMidi.IMA.PDF                  ( readPDFs )
import ZMidi.IMA.GA                   ( runGA )
import ZMidi.IMA.Parameters           ( Parameters )
import Data.Map.Strict                ( Map, empty )
import Control.Concurrent.ParallelIO  ( stopGlobalPool )
--------------------------------------------------------------------------------
-- Commandline argument parsing
--------------------------------------------------------------------------------
data MyArgs = Mode | InputFilepath | InputDirFilepath | OutFile | OutDir
            | SelProfFilepath | RotationPath | TimeSigArg | ModelFilepath
            | GTFilepath | FitFilepath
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
                 argName  = Just "out-file",
                 argData  = argDataDefaulted "filepath" ArgtypeString "out.csv",
                 argDesc  = "Output file for writing CSV data"
               } 
        ,  Arg { argIndex = OutDir,
                 argAbbr  = Just 'u',
                 argName  = Just "out-dir",
                 argData  = argDataDefaulted "filepath" ArgtypeString "",
                 argDesc  = "Output directory for the IMA files"
               }
         , Arg { argIndex = InputFilepath,
                 argAbbr  = Just 'f',
                 argName  = Just "file",
                 argData  = argDataOptional "filepath" ArgtypeString,
                 argDesc  = "Input file midi file to analyse"
               }
         , Arg { argIndex = FitFilepath,
                 argAbbr  = Just 'x',
                 argName  = Just "fit",
                 argData  = argDataOptional "filepath" ArgtypeString,
                 argDesc  = "Input json file with the mixture model parameters"
               }
         , Arg { argIndex = ModelFilepath,
                 argAbbr  = Just 'p',
                 argName  = Just "pars",
                 argData  = argDataOptional "filepath" ArgtypeString,
                 argDesc  = "Input json file with the model parameters"
               }
         , Arg { argIndex = InputDirFilepath,
                 argAbbr  = Just 'd',
                 argName  = Just "dir",
                 argData  = argDataOptional "filepath" ArgtypeString,
                 argDesc  = "Base directory path to test or train"
               }
         , Arg { argIndex = SelProfFilepath,
                 argAbbr  = Just 's',
                 argName  = Just "prof",
                 argData  = argDataOptional "filepath" ArgtypeString,
                 argDesc  = "Input json file specifying the IMA profile bins"
               }
         , Arg { argIndex = GTFilepath,
                 argAbbr  = Just 'g',
                 argName  = Just "gt",
                 argData  = argDataOptional "filepath" ArgtypeString,
                 argDesc  = "Ground-Truth file"
               }
         , Arg { argIndex = RotationPath,
                 argAbbr  = Just 'r',
                 argName  = Just "rot",
                 argData  = argDataOptional "filepath" ArgtypeString,
                 argDesc  = "A JSON file specifying the meter & rotation priors"
                }             
         ]

-- representing the mode of operation
data Mode = CSV | Test | Prof | StoreProf | IMA | GARot | SelBin | Train
          | TrainRot deriving (Eq)

-- | An optional argument that is required by certain program modes
getOptReq :: ArgType a => Args MyArgs -> MyArgs -> String -> (a -> IO b) -> IO b
getOptReq arg a s f = maybe (usageError arg s) f $ getArg arg a

-- Run from CL
main :: IO ()
main = do arg <- parseArgsIO ArgsComplete myArgs
          -- check whether we have a usable mode
          let mode   = case (getRequiredArg arg Mode) of
                         "csv-prof"   -> CSV
                         "test"       -> Test
                         "profile"    -> Prof
                         "store-prof" -> StoreProf
                         "ima"        -> IMA
                         "ga-rot"     -> GARot
                         "select-bin" -> SelBin
                         "train-rot"  -> TrainRot
                         "train"      -> Train
                         m         -> usageError arg ("unrecognised mode: " ++ m)
              
              -- get parameters
              out = getRequiredArg arg OutFile    :: FilePath
              od  = getRequiredArg arg OutDir     :: FilePath
                            
              -- the input is either a file (Left) or a directory (Right)
              input :: Either FilePath FilePath
              input = case ( getArg arg InputFilepath
                           , getArg arg InputDirFilepath ) of
                       (Just f , Nothing) -> Left  f -- file
                       (Nothing, Just d ) -> Right d -- directory
                       _                  -> usageError arg "Invalid filepaths" 
              
              -- r' = getOptReq arg RotationPath "no rotation file found" 
                     -- readJSON :: IO Rotations
              p' = getOptReq arg FitFilepath "no GMM fit file found" readPDFs
              m' = getOptReq arg ModelFilepath "no parameter file found" 
                     readJSON :: IO Parameters
              s' = getOptReq arg SelProfFilepath "no IMA Profile bin selection file found" 
                     readJSONMap :: IO (Map TimeSig [BarRat])

          g <- maybeReadGT $ getArg arg GTFilepath :: IO (Maybe [GTInfo])
          
          -- do the parsing magic
          case (mode, input) of
            (Train, Left  _) -> usageError arg "We can only train on a directory"
            (Train, Right d) -> train 8 d out
          
            (CSV  , Left  f) -> s' >>= \s -> exportCSVProfs s out f
            (CSV  , Right d) -> do s <- s'
                                   writeCSVHeader s out >> mapDir_ (exportCSVProfs s out) d
       
            -- (Test , Left  f) -> do r <- r' ; p <- p' ; s <- s' ; pHeader
                                   -- readMatchPutLn PRot s p r g f >> return ()
            -- (Test , Right d) -> do r <- r' ; p <- p' ; s <- s' ; pHeader
                                   -- x <-mapDir (readMatchPutLn PFile s p r g) d 
                                   -- printMatchAgr . concat . catMaybes $ x            
            (Test , Left  f) -> do m <- m' ; pHeader
                                   readMatchPutLn' PRot m g f >> return ()
            (Test , Right d) -> do m <- m' ; pHeader
                                   x <-mapDir (readMatchPutLn' PFile m g) d 
                                   printMatchAgr . concat . catMaybes $ x
            
            (StoreProf, Left  f) -> exportNSWPStore od f
            (StoreProf, Right d) -> mapDir_ (exportNSWPStore od) d
            
            (IMA  , Left  f) -> readQMidiScore f >>= printIMA
            (IMA  , Right _) -> usageError arg "We can only analyse a file"
            
            (Prof , Left  f) -> do m <- m' 
                                   readNSWPStoreGeneric f >>= either error (analyseProfile g m)
            (Prof , Right _) -> usageError arg "We can only profile a file" 
            
            (GARot, Left  _) -> usageError arg "We can only evolve on a directory"
            (GARot, Right d) -> do p <- p' ; s <- s' 
                                   runGA (QBins 12) s p out d  
          
            (SelBin,Right d) -> foldrDir sumNSWProfs empty d 
                                   >>= writeJSON out . selectQBins 8
            (SelBin,Left  _) -> usageError arg "We need a directory to select the heaviest bins"

            (TrainRot,Right d) -> do p <- p' ; s <- s' 
                                     r <- foldrDir (trainRotPrior s p) (empty, empty) d 
                                     writeRots out . toRotations $ r
            (TrainRot,Left  _) -> usageError arg "We need a directory to train the rotation priors"
            
          stopGlobalPool -- required for using parallel-IO

       
