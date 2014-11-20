{-# OPTIONS_GHC -Wall                   #-}
module ZMidi.IO.IMA ( readNSWPStoreGeneric
                    , exportNSWPStore
                    , exportCSVProfs
                    , writeCSVHeader
                    , Print (..)
                    , pHeader
                    , readMatchPutLn'
                    , readMatchPutLn
                    , trainRotPrior
                    , sumNSWProfs
                    , train
                    -- | * Printing
                    , printMatchLine
                    , printMatchAgr
                    , printIMA
                    , analyseProfile
                    -- * JSON import and export
                    , writeJSON
                    , readJSON
                    , readJSONMap
                    , writeRots
                    ) where

import ZMidi.Score
import ZMidi.IO.Common             -- ( readQMidiScoreSafe, warning )
import ZMidi.IO.RScript
import ZMidi.IMA.Internal
import ZMidi.IMA.Analyse
import ZMidi.IMA.NSWProf           ( NSWPStore (..), NSWProf, setGT, showGTMRProf )
import ZMidi.IMA.GTInfo            ( GTInfo (..), GTMR (..) )
import ZMidi.IMA.SelectProfBins    ( QBinSelection, sumNSWProf, filterBin, filterBin', selectQBins )
import ZMidi.IMA.Rotations         ( Rotations, stdRotations )
import ZMidi.IMA.RNSWMatch         ( PMatch, pickMeters, dontPickMeters
                                   , matchNSWPStore, matchNSWPStore', pickMaxRotation, RotMaps
                                   , avgResult, evalMeter, printGtPMatch
                                   , toRotations)
import ZMidi.IMA.TimeSigSeg        ( TimedSeg (..) )
import ZMidi.IMA.Constants         ( minNrOfProfs )
import ZMidi.IMA.PDF               -- ( IMAPDF, readToPDFs )
import ZMidi.IMA.Parameters
import ZMidi.IMA.RNSWProf          ( toCSV, genHeader, toRNSWProf, toRNSWProfWithTS, toDoubles )

import Data.Map.Strict             ( Map, fromList, toList, foldrWithKey, empty
                                   , insertWith, member, filterWithKey, mapWithKey )
import qualified Data.Map.Strict as M ( filter )

import IMA.InnerMetricalAnalysis hiding           ( Time(..) )

import Text.Printf                 ( printf )
import System.FilePath             ( takeExtension, takeFileName, (</>), (<.>) )
import Data.Char                   ( toLower )
import Data.Ratio                  ( numerator, denominator )
import Data.Binary                 ( encodeFile, decodeFile )
import Data.List                   ( intercalate ) 
import Data.Traversable            ( sequenceA )
import qualified Data.ByteString.Lazy as BL ( appendFile, readFile, writeFile )
import Control.DeepSeq
import Data.Aeson                  ( ToJSON (..), FromJSON (..), decode, encode )

--------------------------------------------------------------------------------
-- Reading and writing 
--------------------------------------------------------------------------------
                         
exportNSWPStore :: FilePath -> FilePath -> IO ()
exportNSWPStore dir i = readNSWPStoreGeneric i >>= either (warning i) write
                 
  where write :: NSWPStore -> IO ()
        write n = do let out = dir </> takeFileName i <.> "prof"
                     encodeFile out n
                     putStrLn ("written: " ++ out)
    
readNSWPStoreGeneric :: FilePath -> IO (Either String NSWPStore)
readNSWPStoreGeneric f =  
  case map toLower . takeExtension $ f of
    ".mid"  -> readQMidiScoreSafe f >>= return . (toNSWPStore f)
    ".prof" -> decodeFile f >>= return . Right 
    ".midi" -> readQMidiScoreSafe f >>= return . (toNSWPStore f)
    e       -> error ("Error: " ++ e ++ " is not an accepted file type")
--------------------------------------------------------------------------------
-- Exporting CSV profiles
--------------------------------------------------------------------------------

-- | Processes a MidiFile, calculates the RNSWProf and writes it to a file
-- as CSV 
exportCSVProfs :: QBinSelection -> FilePath -> FilePath -> IO ()
exportCSVProfs s o i =   readNSWPStoreGeneric i 
                     >>= either (warning i) (BL.appendFile o) . (>>= toCSV s)
    
writeCSVHeader :: QBinSelection -> FilePath -> IO ()
writeCSVHeader m out = writeFile out . genHeader $ m

--------------------------------------------------------------------------------
-- Reading / Writing JSON
--------------------------------------------------------------------------------
     
writeJSON :: ToJSON a => FilePath -> Map TimeSig a -> IO ()
writeJSON fp = BL.writeFile fp . encode . toList 

readJSONMap :: FromJSON a => FilePath -> IO (Map TimeSig a)
readJSONMap fp = do mr <- BL.readFile fp >>= return . decode
                    case mr of 
                      Just r  -> do putStrLn ("read TimeSig Map: " ++ fp)
                                    return . fromList $ r 
                      Nothing -> error "readJSONMap: cannot parse JSON"  

writeRots :: FilePath -> Rotations -> IO()
writeRots fp = BL.writeFile fp . encode 

readJSON :: FromJSON a => FilePath -> IO a
readJSON fp = BL.readFile fp >>=
         maybe (error ("readJSON: cannot decode file: " ++ fp)) return . decode


--------------------------------------------------------------------------------
-- Training
--------------------------------------------------------------------------------

-- TODO test for dir
train :: Int -> FilePath -> FilePath -> IO ()
train b d o = 

  do let csv = "tmp.export.csv"
         fit = "pdf.fit.json" 
         -- replace by CLI parameter
         rs  = "R-Scripts" </> "FitGaus.R"

     -- Count the meters 
     n <- foldrDir countMeters empty d >>= return . M.filter (> minNrOfProfs)
     
         -- selects the timesigs that comply with required minimum of profs
     let selectTS = filterWithKey (\y _ -> member y n)
     
     -- Calculate which profile bins have the heaviest spectral weights
     s <- foldrDir sumNSWProfs empty d >>= return . selectQBins b . selectTS
     
     -- export the profiles for the dataset given a bin selection
     writeCSVHeader s csv >> mapDir_ (exportCSVProfs s csv) d
     
     -- Use R to fit a PDF to the meter profiles
     -- todo more..?
     fit <- fitMeters csv s :: IO (Map TimeSig ToPDF)
     putStrLn "Fitted PDFs to meter profiles"
     
         -- convert the data into TimeSig dependent parameter sets
     let tsps = toTSParams n s fit 
         ips  = map pPDF tsps -- TODO replace by TSParams

     -- estimate the best rotations based on which rotations predict
     -- the meter best on the corpus as a whole
     r <- foldrDir (trainRotPrior s ips) (empty, empty) d  
            >>= return . toRotations
     
     -- wrap all trained information data in Parameters datatype
     BL.writeFile o . encode $ Parameters r tsps
     putStrLn ("written parameters to: " ++ o)
     -- cleanup files...                  

fitMeters :: FilePath -> Map TimeSig [BarRat] -> IO (Map TimeSig ToPDF)
fitMeters csv = sequenceA . mapWithKey (fitMeter csv)

--------------------------------------------------------------------------------
-- Matching
--------------------------------------------------------------------------------  

data Print = PRot | PFile | None

readMatchPutLn' :: Print -> Parameters -> Maybe [GTInfo] -> FilePath 
                -> IO (Maybe ([(GTMR, PMatch)]))
readMatchPutLn' prnt pars mGT fp = 
  do let f = case prnt of
               PRot  -> printMatchLine . dontPickMeters 
               PFile -> printMatchLine . pickMeters 
               None  -> \x -> return $!! pickMeters $!! x 
         -- update a ground-truth, if any
         g = maybe id setGT mGT
         
         -- TODO replace the code below by passing the Parameters type through
         
         
         
     -- read the MIDI or profile data
     ima <- readNSWPStoreGeneric fp :: IO (Either String NSWPStore)
     case ima of
       Left  w -> warning fp w >> return Nothing 
       Right x -> (f . matchNSWPStore' pars $ x) >>= return . Just

readMatchPutLn :: Print -> QBinSelection -> [IMAPDF] -> Rotations 
               -> Maybe [GTInfo] -> FilePath -> IO (Maybe ([(GTMR, PMatch)]))
readMatchPutLn prnt s ps r mGT fp = 
  do let f = case prnt of
               PRot  -> printMatchLine . dontPickMeters 
               PFile -> printMatchLine . pickMeters 
               None  -> \x -> return $!! pickMeters $!! x 
         -- update a ground-truth, if any
         g = maybe id setGT mGT
         
     -- read the MIDI or profile data
     ima <- readNSWPStoreGeneric fp :: IO (Either String NSWPStore)
     case ima of
       Left  w -> warning fp w >> return Nothing 
       Right x -> (f . matchNSWPStore r s ps . g $ x) >>= return . Just

printMatchLine ::  [(GTMR, PMatch)] -> IO [(GTMR, PMatch)]
printMatchLine m = do putStrLn . intercalate "\n" . map printGtPMatch $ m 
                      return m

printMatchAgr ::  [(GTMR, PMatch)] -> IO ()
printMatchAgr = print . avgResult . evalMeter

trainRotPrior :: QBinSelection -> [IMAPDF] -> FilePath -> RotMaps -> IO RotMaps  
trainRotPrior s ps fp m = 
  do let r   = stdRotations -- This should be happening outside this function
                            -- now it is calculated repeatedly
         f x = pickMaxRotation (matchNSWPStore r s ps x) m
     ima <- readNSWPStoreGeneric fp :: IO (Either String NSWPStore)
     either (\x -> warning fp x >> return m) return (ima >>= f)

pHeader :: IO ()
pHeader = putStrLn "Annotated\tEstimated\tMatch\tLog-Prob\tAnnotated\tEstimated\tMatch\tRot-Prior\tFile"
     
--------------------------------------------------------------------------------
-- QBin and Metre Selection
--------------------------------------------------------------------------------

sumNSWProfs :: FilePath -> Map TimeSig NSWProf -> IO (Map TimeSig NSWProf)
sumNSWProfs fp m = do d <- readNSWPStoreGeneric fp 
                      case d >>= sumNSWProf m of
                        Left  w -> warning fp w >> return m
                        Right p -> return p 
                      
countMeters :: FilePath -> Map TimeSig Int -> IO (Map TimeSig Int)
countMeters i m =   readNSWPStoreGeneric i 
                >>= either (\x -> warning i x >> return m) (return . count)
  
  where count :: NSWPStore -> Map TimeSig Int
        count = foldr c m . nswps
        
        c :: (GTMR, Map TimeSig NSWProf) -> Map TimeSig Int -> Map TimeSig Int 
        c (GTMR ts _r, _) m' = insertWith (+) ts 1 m'

--------------------------------------------------------------------------------
-- Printing the Inner Metrical Analysis
--------------------------------------------------------------------------------

-- printing the inner metrical analysis and the midi score data
printIMA :: QMidiScore -> IO ()
printIMA m = mapM_ (starMeter (ticksPerBeat . qMidiScore $ m)) 
           . either error id . doIMApreprocess $ m where
          
  -- Prints an Inner metrical analysis. The printed weights are normalised by
  -- the maximum weight found in the song.
  starMeter :: TPB -> SWMeterSeg -> IO ()
  starMeter tb (TimedSeg (Timed t ts) s) = 
    do putStrLn . printf ("%6d: ======================= " ++ show ts 
                           ++ " =======================" ) $ t
       mapM_ toLine s where
                      
    -- prints one line e.g. "  2112:   2 -  1 /  2 1D : 397392 ***************"
    toLine :: Timed (Maybe ScoreEvent, SWeight) -> IO ()
    toLine (Timed g (se,w)) = 
      let (br, BarRat r) = getBarRat ts tb g
      in putStrLn (printf ("%6d: %3d - %2d / %2d" ++ showMSE se ++ ": %6d " ++ toStar w) 
                  (g+t) -- we add the time stamp of the meter 
                         -- which is 0 if there are no meter changes
                  br (numerator r) (denominator r) w)
                  
    d = fromIntegral . maximum . map (snd . getEvent) $ s :: Double
    
    toStar :: SWeight -> String
    toStar x = stars (fromIntegral x / d)
                  
    showMSE :: Maybe ScoreEvent -> String
    showMSE = maybe "    " (show . pitch) 
    
-- NOTE: for the plotting of profiles it would be good to revive the 
-- time-signature and rotation CLI arguments. 
    
-- Analyses a MidiFile verbosely by printing the spectral weight profiles
analyseProfile :: Maybe [GTInfo] -> Parameters -> NSWPStore -> IO ()
analyseProfile mGT ps n =
  putStrLn . intercalate "\n" $ (nswpsFile n : (concatMap prnt . nswps . g $ n))
  
  where -- g = maybe (const (error "no groundtruth")) setGT mGT :: NSWPStore -> NSWPStore
        g = maybe id setGT mGT
        
        prnt :: (GTMR, Map TimeSig NSWProf) -> [String]
        prnt x@(GTMR _ts r, m) = showGTMRProf x : "qbin selections:" 
                               : foldrWithKey select [] m
        
          where select :: TimeSig -> NSWProf -> [String] -> [String]
                select t p y | not (hasParams ps t) 
                             = ("Timesig: " ++ show t ++ " not supported") : y
                             | otherwise 
                             = ("TimeSig:" ++ show t) 
                             : (show $ filterBin' ps r t p) 
                             : (show . toDoubles . toRNSWProf (getParams ps t) r $ p)
                             : "" : y   
       
