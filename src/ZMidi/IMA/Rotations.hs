{-# OPTIONS_GHC -Wall                   #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module ZMidi.IMA.Rotations ( -- * Rotations
                             Rot (..)
                           , RPrior (..)
                           , Rotations
                           , getRot
                           , stdRotations
                           , timeSigRots
                           , normPriors
                           , rotate
                           , showRotations
                           ) where

import ZMidi.Score.Datatypes         -- ( TimeSig (..) , Beat(..) , BeatRat (..) )
import ZMidi.IMA.Internal             ( lookupErr )
import ZMidi.IMA.Constants            ( acceptedTimeSigs )
import Data.List                      ( intercalate )
import Data.Csv                       ( FromField (..) )
import Data.Ratio                     ( (%), Ratio, denominator, numerator) 
import qualified Data.Map.Strict as M ( map, foldr )
import Data.Map.Strict                ( Map, empty,  insert, foldrWithKey )
import Data.ByteString.Char8          ( readInt, ByteString )
import Data.Aeson                     ( ToJSON (..), FromJSON (..))
import Data.Binary                    ( Binary )
import qualified Data.ByteString.Char8 as BC ( drop )
import Control.Arrow                  ( second )
import Control.Applicative            ( pure )
import Control.DeepSeq                ( NFData )
import Text.Printf                    ( printf, PrintfArg)
import System.Random                  ( Random (..) )

--------------------------------------------------------------------------------
-- Rotations
--------------------------------------------------------------------------------

-- | Returns a list of four 'Rot'ations per time signature numerator:
-- stdRotations :: QBins -> (QBins -> TimeSig -> [(Rot, RPrior)]) -> Rotations
stdRotations :: (TimeSig -> [(Rot, RPrior)]) -> Rotations
stdRotations f = normPriors $ foldr g empty acceptedTimeSigs
  where g ts m = insert ts (f ts) m

-- Considering twelve bins we rotate at bins 0, 3, 6, etc.
-- threePerNum :: QBins -> TimeSig -> [(Rot, RPrior)]
-- threePerNum (QBins q) ts = reverse $ map f [0, 3 .. (nrB - 3)]
  -- where f x = (Rot (x % nrB), RPrior 1.0 )
        -- nrB = tsNum ts * q

-- dupleRots :: QBins -> TimeSig -> [(Rot, RPrior)]
-- dupleRots (QBins q) ts = reverse $ map toRotPr 8 

timeSigRots :: TimeSig -> [(Rot, RPrior)]
timeSigRots ts = case ts of 
                   (TimeSig 4 4 _ _) -> genRots 8
                   (TimeSig 2 4 _ _) -> genRots 8
                   (TimeSig 3 4 _ _) -> genRots 6
                   (TimeSig 6 8 _ _) -> genRots 6
                   (TimeSig 12 8 _ _) -> genRots 12
                   _ -> error ("toRots: unsupporte timesignature" ++ show ts) 

genRots :: Int -> [(Rot, RPrior)]
genRots d = reverse . map (toRotPr d) $ [0 .. pred d] where
        
  toRotPr :: Int -> Int -> (Rot, RPrior)
  toRotPr d n = (Rot (n % d), RPrior 1.0)


-- | normalises the 'Rotations' such that /all/ priors to sum to 1.0
normPriors :: Rotations -> Rotations
normPriors r = let s = sumPriors r in M.map (map (second (/ s))) r where
               
  sumPriors :: Rotations -> RPrior
  sumPriors = M.foldr perTS 0 where
    
    perTS :: [(Rot, RPrior)] -> RPrior -> RPrior
    perTS l s = s + foldr (\x y -> y + snd x) 0 l

-- | normalises the 'Rotations' such that the priors to sum to 1.0 
-- /per time signature/
{- 
normPriorsPerTS :: Rotations -> Rotations
normPriorsPerTS = M.map norm where

  norm :: [(Rot, RPrior)] -> [(Rot, RPrior)]
  norm x = let s = sum . snd . unzip $ x 
           in map (second (/ s) ) x
-}
           
getRot :: Rotations -> TimeSig -> [(Rot,RPrior)]
getRot r t = lookupErr ("QBinSelection.getRot: TimeSig not found "++ show t) r t

                   
type Rotations = Map TimeSig [(Rot, RPrior)]
  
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
showRotations = foldrWithKey showRPs "" where

  showRPs :: TimeSig -> [(Rot, RPrior)] -> String -> String
  showRPs t r s = let (rs,ps) = unzip . reverse $ r
                  in intercalate "\n" [s, show t ++ ":", showRs rs, showPs ps]

  showRs :: [Rot] -> String
  showRs rs = intercalate "   " . map (show . rot) $ rs

  showPs :: [RPrior] -> String
  showPs ps = concatMap (\p -> printf "%.5f " p) ps