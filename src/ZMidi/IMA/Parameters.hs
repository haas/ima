{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE OverloadedStrings          #-}
module ZMidi.IMA.Parameters ( TSParams (..)
                            , Parameters (..)
                            , toTSParams
                            , getParams
                            , hasParams
                            ) where

import ZMidi.Score.Datatypes          ( TimeSig (..), BarRat )
-- import ZMidi.IMA.SelectProfBins
import ZMidi.IMA.Rotations
import ZMidi.IMA.PDF
import ZMidi.IMA.Internal             ( lookupErr )
import Data.Aeson                 -- ( ToJSON (..), FromJSON (..))
import GHC.Generics                   ( Generic )
import Control.Applicative
import Control.Monad                  ( mzero )
import Data.Map.Strict                ( Map  )
import qualified Data.Map.Strict as M ( map, foldr )
import Data.List                      ( find )
import Data.Maybe                     ( isJust )

data Parameters = Parameters { pRotations :: Rotations
                             , pTSParams  :: [TSParams]
                             } deriving (Generic)
                             
instance ToJSON Parameters
instance FromJSON Parameters
                    
data TSParams = TSParams { pTimeSig    :: TimeSig
                         , pQBinSelect :: [BarRat]
                         , pToPDF      :: ToPDF
                         , pPDF        :: IMAPDF
                         , pTSPrior    :: Double
                         } deriving (Generic)
                         
instance ToJSON TSParams where
  toJSON (TSParams ts s tpdf _ip p) = object [ "timeSig"   .= ts
                                             , "selection" .= s
                                             , "pdf"       .= tpdf
                                             , "tsPrior"   .= p ]
                                             
instance FromJSON TSParams where 
  parseJSON (Object v) = toTSParams'      <$>
                         v .: "timeSig"   <*>
                         v .: "selection" <*>
                         v .: "pdf"       <*>
                         v .: "tsPrior"
  parseJSON _          = mzero 
  
toTSParams' :: TimeSig -> [BarRat] -> ToPDF -> Double -> TSParams
toTSParams' ts s tpdf p = TSParams ts s tpdf (toIMAPDF tpdf) p
  
toTSParams :: Map TimeSig Int -> [ToPDF] -> (TimeSig,[BarRat]) -> TSParams
toTSParams m pfs (ts, s) = 
  let f = findByTS ts pfs 
      p = toMeterPrior m
  in  TSParams ts s f (toIMAPDF f) 
      (lookupErr ("toTSParams: timeSig not found: " ++ show ts) p ts)

        
toMeterPrior :: Map TimeSig Int -> Map TimeSig Double
toMeterPrior m = let s = fromIntegral $ M.foldr (+) 0 m
                 in M.map ((/s) . fromIntegral) m
                 
getParams :: Parameters -> TimeSig -> TSParams
getParams p ts = maybe (error ("getParams: can't find timesig: " ++ show ts)) id
               . findParams p $ ts
               
hasParams :: Parameters -> TimeSig -> Bool
hasParams p = isJust . findParams p 

findParams :: Parameters -> TimeSig -> Maybe TSParams
findParams p ts = find (\x -> pTimeSig x == ts) . pTSParams $ p
                        