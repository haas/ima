{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE OverloadedStrings          #-}
module ZMidi.IMA.Parameters ( TSParams (..)
                            , Parameters (..)
                            , toTSParams
                            ) where

import ZMidi.Score.Datatypes      ( TimeSig (..), BarRat )
import ZMidi.IMA.SelectProfBins
import ZMidi.IMA.Rotations
import ZMidi.IMA.PDF
import Data.Aeson                 -- ( ToJSON (..), FromJSON (..))
import GHC.Generics               ( Generic )
import Control.Applicative
import Control.Monad              ( mzero )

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
  
toTSParams :: [ToPDF] -> (TimeSig,[BarRat]) -> TSParams
toTSParams ps (ts, s) = let p = findByTS ts ps 
                        in  TSParams ts s p (toIMAPDF p) (toPdfPrior p)


stdParams :: Parameters
stdParams = undefined

stdTSParams :: TimeSig -> TSParams
stdTSParams = undefined