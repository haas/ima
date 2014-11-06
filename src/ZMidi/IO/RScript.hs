module ZMidi.IO.RScript where
import System.IO            -- ( Handle, hGetContents )
import System.FilePath      ( (</>) )
import System.Process 
import System.Exit          ( ExitCode (..) )
import Control.Monad        ( when )

-- main :: IO ()
-- main = runRScript ("D:\\" </> "Haskell" </> "zmidi-basic" </> "R-Scripts" </> "FitGaus.R")
                  -- (".." </> ".." </> ".." </> "out.csv") 
                  -- ("test.json")

-- | Takes an R script to run, the input file, and the output file.
-- N.B. this function assumes that "RScript" is on the path
runRScript :: FilePath -> FilePath -> FilePath -> IO ()
runRScript scr inp out = 
  do let rProc = (proc "Rscript" [ "--vanilla"
               -- , "--verbose"
                  , "-e"
                  , show ( "source('" ++ scr ++ "')")
                  , "-e" 
                  , show ( "fitAll('"++ inp ++ "','" ++ out ++"');q()")
                  ] ) 
                    { -- capture the streams, not printing anything
                      std_out = CreatePipe 
                      -- print possible errors to the std. out
                    , std_err = Inherit
                    }
  
     -- hdl <- openFile "myLog.txt" WriteMode
     (_,_out,_err,ph) <- createProcess $ rProc

     -- hGetContents out >>= hPutStr hdl
     
     x <- waitForProcess ph
     when (x /= ExitSuccess) (hPutStr stderr "RScript failed to exit normally")
          