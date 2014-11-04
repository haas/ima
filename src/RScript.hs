module RScript where
import System.IO            -- ( Handle, hGetContents )
import System.FilePath      ( (</>) )
import System.Process 
import System.Exit          ( ExitCode (..) )
import Control.Monad        ( when )

main :: IO ()
-- main = do (_,Just out, Just err,ph) <- runRScript ("D:\\" </> "R" </> "r-scripts" </> "FitGaus.R")
main = do (_,_out,_err,ph) <- runRScript ("D:\\" </> "R" </> "r-scripts" </> "FitGaus.R")
                                         (".." </> "out.csv") 
                                         ("test.json")
          -- hGetContents err >>= hPutStr stderr 
          -- hGetContents out >>= hPutStr stdout
          x <- waitForProcess ph
          when (x /= ExitSuccess) (hPutStr stderr "RScript failed to exit normally")
          
          
          
-- | Takes a home directory, an R script to run, and the function to call.
-- 'runRScript' will return @(mb_stdin_hdl, mb_stdout_hdl, mb_stderr_hdl, ph)@
runRScript :: FilePath -> FilePath -> FilePath 
           -> IO (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle) 
runRScript src inp out =
  createProcess (proc "Rscript" [ "--vanilla"
                                , "--verbose"
                                , "-e"
                                , show ( "source('" ++ src ++ "')")
                                , "-e" 
                                , show ( "fitAll('"++ inp ++ "','" ++ out ++"');q()")
                                ] 
                                ) -- { std_out = CreatePipe 
                                  -- , std_err = CreatePipe 
                                 -- }