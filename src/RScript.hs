module RScript where
import System.IO            -- ( Handle, hGetContents )
import System.FilePath      ( (</>) )
import System.Process 
import System.Exit          ( ExitCode (..) )
import Control.Monad        ( when )

main :: IO ()
main = do hdl <- openFile "myLog.txt" WriteMode
          (_,Just out,_err,ph) <- createProcess $ runRScript
              ("D:\\" </> "Haskell" </> "zmidi-basic" </> "R-Scripts" </> "FitGaus.R")
              (".." </> "out.csv") 
              ("test.json")

          hGetContents out >>= hPutStr hdl
          
          x <- waitForProcess ph
          when (x /= ExitSuccess) (hPutStr stderr "RScript failed to exit normally")
          
          
          
-- | Takes an R script to run, the input file, and the output file
runRScript :: FilePath -> FilePath -> FilePath -> CreateProcess
runRScript src inp out =
  (proc "Rscript" [ "--vanilla"
               -- , "--verbose"
                  , "-e"
                  , show ( "source('" ++ src ++ "')")
                  , "-e" 
                  , show ( "fitAll('"++ inp ++ "','" ++ out ++"');q()")
                  ] 
                  ) { std_out = CreatePipe -- capture the streams
                    , std_err = CreatePipe 
                    }