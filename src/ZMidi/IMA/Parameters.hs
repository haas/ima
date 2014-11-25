{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE OverloadedStrings          #-}
module ZMidi.IMA.Parameters ( TSParams (..)
                            , Parameters (..)
                            , toTSParams
                            , getParams
                            , hasParams
                            , summary
                            ) where

import ZMidi.Score.Datatypes          ( TimeSig (..), BarRat (..) )
-- import ZMidi.IMA.SelectProfBins
import ZMidi.IMA.Rotations
import ZMidi.IMA.PDF
import ZMidi.IMA.Internal             ( lookupErr )
import Data.Aeson                 -- ( ToJSON (..), FromJSON (..))
import GHC.Generics                   ( Generic )
import Control.Applicative
import Control.Monad                  ( mzero )
import Data.Map.Strict                ( Map, keys  )
import qualified Data.Map.Strict as M ( map, foldr )
import Data.List                      ( find, intercalate )
import Data.Maybe                     ( isJust )
import Text.Printf                    ( printf )

data Parameters = Parameters { pRotations :: Rotations
                             , pTSParams  :: [TSParams]
                             } deriving (Generic, Ord, Eq)
                             
instance Show Parameters where show = summary
instance Read Parameters where readsPrec _ = undefined
instance ToJSON Parameters
instance FromJSON Parameters
                    
data TSParams = TSParams { pTimeSig    :: TimeSig
                         , pQBinSelect :: [BarRat]
                         , pToPDF      :: ToPDF
                         , pPDF        :: IMAPDF
                         , pTSPrior    :: Double
                         } deriving (Generic)
       
instance Show TSParams where show = printTS
instance Read TSParams where readsPrec _ = undefined
instance Ord TSParams where
  -- we don't really use this (needed for the GA), so compare by time sig prior
  compare a b = compare (pTSPrior a) (pTSPrior b)
  
instance Eq TSParams where 
  -- ingore the actual PDF, just comparing the PDF description is enough
  (TSParams ta ba fa _ pa) == (TSParams tb bb fb _ pb) =  ta == tb && ba == bb
                                                       && fa == fb && pa == pb
                         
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
  
-- Given a Maps with meter counts, bin selection, and probability density 
-- functions, create 'TSParams' 
toTSParams :: Map TimeSig Int -> Map TimeSig [BarRat] -> Map TimeSig ToPDF
           -> [TSParams]
toTSParams n s f = map toTSParam . keys $ s

  where p = toMeterPrior n :: Map TimeSig Double
  
        lkup :: Map TimeSig a -> TimeSig -> a
        lkup m t = lookupErr ("toTSParams: timeSig not found: " ++ show t) m t
       
        toTSParam :: TimeSig -> TSParams
        toTSParam ts = let pdf = lkup f ts 
                       in TSParams ts (lkup s ts) pdf (toIMAPDF pdf) (lkup p ts)        
        
toMeterPrior :: Map TimeSig Int -> Map TimeSig Double
toMeterPrior m = let s = fromIntegral $ M.foldr (+) 0 m
                 in M.map ((/s) . fromIntegral) m
   
-- toTSParam :: TimeSig -> [BarRat] -> 
   
getParams :: Parameters -> TimeSig -> TSParams
getParams p ts = maybe (error ("getParams: can't find timesig: " ++ show ts)) id
               . findParams p $ ts
               
hasParams :: Parameters -> TimeSig -> Bool
hasParams p = isJust . findParams p 

findParams :: Parameters -> TimeSig -> Maybe TSParams
findParams p ts = find (\x -> pTimeSig x == ts) . pTSParams $ p

-- | Prints a summary of a 'Parameters' type
summary :: Parameters -> String
summary = intercalate "\n" . map printTS . pTSParams 

printTS :: TSParams -> String
printTS (TSParams ts b _ _ p) = 
  show ts ++ ": " ++ printf "%.2f : " p ++ show (map barRat b)
                        