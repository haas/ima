{-# OPTIONS_GHC -Wall                   #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE DeriveGeneric              #-}
module ZMidi.IMA.Rotations ( -- * Rotations
                             Rot (..)
                           , RPrior (..)
                           , Rotations (..)
                           , MeterKind (..)
                           , toMeterKind
                           , getRot
                           , stdRotations
                           , noRotations
                           -- , timeSigRots
                           , normPriors
                           , rotate
                           , showRotations
                           ) where

import ZMidi.Score.Datatypes         -- ( TimeSig (..) , Beat(..) , BeatRat (..) )
import Data.List                      ( intercalate )
import Data.Csv                       ( FromField (..) )
import Data.Ratio                     ( (%), Ratio, denominator, numerator) 
import Data.ByteString.Char8          ( readInt, ByteString )
import Data.Aeson                     ( ToJSON (..), FromJSON (..))
import Data.Binary                    ( Binary )
import qualified Data.ByteString.Char8 as BC ( drop )
import Control.Arrow                  ( second )
import Control.Applicative            ( pure )
import Control.DeepSeq                ( NFData )
import Text.Printf                    ( printf, PrintfArg)
import System.Random                  ( Random (..) )
import GHC.Generics                   ( Generic )

--------------------------------------------------------------------------------
-- Rotations
--------------------------------------------------------------------------------


data Rotations = Rotations { duple  :: [(Rot, RPrior)]
                           , triple :: [(Rot, RPrior)]
                           } deriving (Show, Generic, Read, Ord, Eq)
                   
instance ToJSON   Rotations
instance FromJSON Rotations
                   
data MeterKind = Duple | Triple deriving (Eq, Show)
                   
getRot :: Rotations -> TimeSig -> [(Rot,RPrior)]
getRot r ts = case toMeterKind ts of
                Duple  -> duple  r
                Triple -> triple r

toMeterKind :: TimeSig -> MeterKind
toMeterKind ts = case ts of 
                   (TimeSig 4 4 _ _)  -> Duple
                   (TimeSig 2 4 _ _)  -> Duple
                   (TimeSig 2 2 _ _)  -> Duple
                   (TimeSig 3 4 _ _)  -> Triple
                   (TimeSig 6 8 _ _)  -> Triple
                   (TimeSig 12 8 _ _) -> Duple
                   _ -> error ("getMeterKind: unsupported time signature" ++ show ts) 
                   
-- | Returns a list of four 'Rot'ations per time signature numerator:
-- stdRotations :: QBins -> (QBins -> TimeSig -> [(Rot, RPrior)]) -> Rotations
stdRotations ::  Rotations
stdRotations = normPriors $ Rotations (genRots 8) (genRots 6)

noRotations :: Rotations 
noRotations = let one = [(Rot (0 % 1), RPrior 1.0)] in  Rotations one one

genRots :: Int -> [(Rot, RPrior)]
genRots d = reverse . map toRotPr $ [0 .. pred d] where
        
  toRotPr :: Int -> (Rot, RPrior)
  toRotPr n = (Rot (n % d), RPrior 1.0)


-- | normalises the 'Rotations' such that /all/ priors to sum to 1.0
normPriors :: Rotations -> Rotations
normPriors (Rotations d t) = Rotations (f d) (f t) where

  f x = map (second (/ (sumPriors x))) x
               
  sumPriors :: [(Rot, RPrior)] -> RPrior
  sumPriors = foldr (\x y -> snd x + y) 0 where

-- NOTE: if we use BarRat internally we can probably drop the Rot newtype

-- | The Rotation
newtype Rot = Rot { rot :: Ratio Int } 
                  deriving ( Eq, Show, Num, Ord, Enum, Real, Read, FromJSON, ToJSON, NFData, Binary )

-- | A prior for the Rotation
newtype RPrior = RPrior { rprior :: Double }
                  deriving ( Eq, Show, Num, Ord, Enum, Real, Floating, Read
                           , Fractional, RealFloat, RealFrac, FromJSON, ToJSON
                           , Random, PrintfArg, NFData)
                  
-- | for Parsing
instance FromField Rot where
  parseField r = let pInt :: ByteString -> (Int, ByteString)
                     pInt = maybe (error ("FromField Rot: Invalid rotation: " ++ show r)) id . readInt 
                     (num, x) = pInt r
                 in case num of 
                      -- a zero means no rotation
                      
                      -- TODO this can go, we only use "X % Y"
                      
                      0 -> pure $ Rot (0 % 1)
                      -- parse (<Int>)<somthing of 3 chars><Int>
                      _ -> pure $ Rot (num % (fst . pInt $ BC.drop 3 x))


-- | Rotates a BarRat clockwise
-- TODO: remove the positivity check, as we don't use any negative rotations
rotate :: Rot -> BarRat -> BarRat 
rotate (Rot r) (BarRat b) 
  | d >= 0 && d <= 1 && r < 1 = BarRat m 
  | otherwise                 = error ("rotate: invalid rotation " ++ show r)
      where (d,m) = ratDivMod (b + r) 
                               
ratDivMod :: Integral a => Ratio a -> (a, Ratio a)
ratDivMod r = let d = denominator r in second (% d) (numerator r `divMod` d)

showRotations :: Rotations -> String
showRotations (Rotations d t) =    "duple:\n" ++ showRPs d
                             ++ "\ntriple:\n" ++ showRPs t where

  showRPs :: [(Rot, RPrior)] -> String
  showRPs r = let (rs,ps) = unzip . reverse $ r
              in intercalate "\n" [ showRs rs, showPs ps ]

  showRs :: [Rot] -> String
  showRs rs = intercalate "   " . map (show . rot) $ rs

  showPs :: [RPrior] -> String
  showPs ps = concatMap (\p -> printf "%.5f " p) ps