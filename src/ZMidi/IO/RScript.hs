module ZMidi.IO.RScript where
import System.IO            -- ( Handle, hGetContents )
import System.FilePath      ( (</>) )
import System.Directory     ( removeFile )
import System.Process 
import System.Exit          ( ExitCode (..) )
import Control.Monad        ( when )

import Data.Ratio           ( numerator, denominator, (%) )
import Data.List            ( intercalate )

import ZMidi.Score.Datatypes 
import ZMidi.IMA.PDF


-- main :: IO ()
-- main = runRScript ("D:\\" </> "Haskell" </> "zmidi-basic" </> "R-Scripts" </> "FitGaus.R")
                  -- (".." </> ".." </> ".." </> "out.csv") 
                  -- ("test.json")

-- | Takes an R script to run, and the function name to call
-- N.B. this function assumes that "RScript" is on the path
runRScript :: FilePath -> String -> IO ()
runRScript scr fcall = 
  do let rProc = (proc "Rscript" [ "--vanilla"
               -- , "--verbose"
                  , "-e"
                  , show ( "source('" ++ scr ++ "')")
                  , "-e" 
                  -- , show ( "fitAll('"++ inp ++ "','"++ toRSelection p ++ out ++"')")
                  , show ( fcall )
                  ] ) 
                    { -- capture the streams, not printing anything
                      -- std_out = CreatePipe 
                      std_out = Inherit 
                      -- print possible errors to the std. out
                    , std_err = Inherit
                    }
  
     -- hdl <- openFile "myLog.txt" WriteMode
     (_,_out,_err,ph) <- createProcess $ rProc

     -- hGetContents out >>= hPutStr hdl
     
     x <- waitForProcess ph
     when (x /= ExitSuccess) (hPutStr stderr "RScript failed to exit normally")
          
fitMeter :: FilePath -> TimeSig -> [BarRat] -> IO ToPDF
fitMeter csv ts s = 
  do let out = "out.json"
     runRScript ("D:\\Haskell" </> "zmidi-basic" </> "R-Scripts" </> "FitGaus.R")
                (toMeterFitCall csv ts s out)
     pdf <- readToPDFs out
     removeFile out
     case pdf of
       [p] -> return p
       _   -> error "fitMeter: did not find 1 PDF"
                             
toMeterFitCall :: FilePath -> TimeSig -> [BarRat] -> FilePath -> String
toMeterFitCall i t s o = 
  "fitAll('"++ i ++ "',\""++ show t ++ "\"," ++ toRSelect s ++ ",'"++ o ++"')"
         
-- c("X1.4","X3.4","X0.1", "X2.3")         
toRSelect :: [BarRat] -> String
toRSelect b = "c(" ++ (intercalate "," . map toStr $ b) ++ ")" where

  toStr :: BarRat -> String
  toStr (BarRat r) = "\"X" ++ show (numerator r) ++ '.' : show (denominator r) ++ "\""