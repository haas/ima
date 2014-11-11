module ZMidi.IMA.RNSWProf ( RNSWProf (..)
                          -- , toRNSWProf
                          , toRNSWProfWithTS
                          , toRNSWProf
                          , toDoubles
                          , toCSV
                          , genHeader
                          ) where
                     
import Data.ByteString.Lazy          ( ByteString )
-- import qualified Data.ByteString.Lazy as BL 
import Data.Csv              hiding ()             
import ZMidi.Score.Datatypes 
import ZMidi.Score.Quantise          ( QBins)
import ZMidi.IMA.NSWProf             ( NSWeight (..), normSWProfByBar, NSWProf
                                     , NSWPStore (..), getProf )
import ZMidi.IMA.Analyse             ( toSWProfWithTS, SWMeterSeg )
import ZMidi.IMA.TimeSigSeg          ( TimedSeg (..))
import ZMidi.IMA.SelectProfBins      ( filterToList, filterToList', QBinSelection, getSel )
import ZMidi.IMA.Rotations           ( Rot (..) )
import ZMidi.IMA.GTInfo              ( GTMR (..) )
import ZMidi.IMA.Parameters          ( Parameters (..), TSParams (..) )

import Data.List                     ( intercalate )
import Data.Maybe                    ( fromJust )
import Data.Ratio                    ( numerator, denominator)
import Data.Map.Strict               ( Map, member )
import qualified Data.Map.Strict as M( lookup )
import Text.Printf                   ( printf )

-- | Reduced Normalised Spectral Weight Profile. It contains a list with the 
-- most a prominent weights of a 'NSWProf', ordered by their weight.
data RNSWProf = RNSWProf TimeSig [NSWeight] deriving (Eq)

instance Show RNSWProf where
  show (RNSWProf ts l) = show ts ++ ": " ++ concatMap (printf "%.2f ") l

instance ToField    NSWeight where toField (NSWeight w) = toField w
instance ToField    TimeSig  where 
  toField (TimeSig n d _ _) = toField (show n ++ "/" ++ show d)
  toField  NoTimeSig        = toField "n/a"
  
instance ToRecord RNSWProf where
  toRecord (RNSWProf ts p) = record (toField ts : map toField p)

-- | outputs just the weigths in a 'RNSWProf' as a list of Doubles
toDoubles :: RNSWProf -> [Double]
toDoubles (RNSWProf t w) = map nsweight w

-- | Top-level function that converts a 'QMidiFile' into CSV-writeable profiles
toCSV :: QBinSelection -> NSWPStore -> Either String ByteString
toCSV s n = 
  let -- ignore rotation in this export (rotation is not annotated in MIDI data)
      f :: (GTMR, Map TimeSig NSWProf) -> Either String RNSWProf
      f (GTMR ts _, ps) = case M.lookup ts ps of
           Just p -> if member ts s 
                     then Right $ toRNSWProfWithTS 0 ts s p -- no rotation
                     else Left ("toCSV: Timesignature not selected: " ++ show ts)
           _ -> Left ("toCSV: TimeSignature not found in NSWPStore: " ++ show ts)
  
  in (mapM f . nswps $ n) >>= return . encode
               
-- | transforms a 'NSWProf' into a n 'RNSWProf' given a particular 'TimeSig'
toRNSWProfWithTS :: Rot -> TimeSig -> QBinSelection -> NSWProf -> RNSWProf
toRNSWProfWithTS r ts s = RNSWProf ts . filterToList r s ts
  
-- | transforms a 'NSWProf' into a n 'RNSWProf' given a 'TSParams' and a 'Rot'  
toRNSWProf :: TSParams -> Rot -> NSWProf -> RNSWProf
toRNSWProf p r = RNSWProf (pTimeSig p) . filterToList' p r
       
-- | writes a CSV Header to a file 
genHeader :: QBinSelection -> String
genHeader m = (++ "\n") . intercalate "," $ "meter" : 
              (map printKey . fromJust . M.lookup (TimeSig 4 4 0 0) $ m) where
            
  printKey :: BarRat -> String
  printKey (BarRat br) = show (numerator br) ++ "." ++ show (denominator br)            