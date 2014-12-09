{-# OPTIONS_GHC -Wall                    #-}
{-# LANGUAGE GeneralizedNewtypeDeriving  #-}
-- | This module deals with selecting the SWProf bins used to estimate the meter
module ZMidi.IMA.SelectProfBins ( getSel
                                , filterBin
                                , filterBin'
                                , filterToList
                                , filterToList'
                                , select
                                , QBinSelection
                                , stdSelection
                                -- * Select QBins on avg weight
                                , sumNSWProf
                                -- * Profile differences
                                , toDiffMaps
                                , diffs
                                , DiffMaps
                                -- * Utilities
                                , selectQBins
                                , addBin
                                ) 
                                where

import Prelude                 hiding ( sequence )
import ZMidi.Score.Datatypes         -- ( TimeSig (..) , Beat(..) , BeatRat (..) )
import ZMidi.IMA.Internal             ( lookupErr, lookupE )
import ZMidi.IMA.NSWProf
import ZMidi.IMA.Rotations            ( Rot (..), rotate )
import ZMidi.IMA.GTInfo               ( GTMR (..) )
import ZMidi.IMA.Parameters           ( Parameters (..), TSParams (..), getParams )
import ZMidi.IMA.Constants            ( normAlpha )

import Data.List                      ( sort, sortBy, nub )
import Data.Foldable                  ( foldrM )
import Data.Ord                       ( comparing, Down (..) )
import Data.Ratio                     ( (%) )
import Data.Traversable               ( sequence )
import qualified Data.Map.Strict as M ( map, lookup, foldr )
import Data.Map.Strict                ( Map, toAscList, filterWithKey
                                      , findWithDefault, unionWith, insertWith
                                      , foldrWithKey )
import Control.Arrow                  ( second )

--------------------------------------------------------------------------------
-- QBinSelection stuff
--------------------------------------------------------------------------------


                   
-- | A selection of the SWProf bins with the strongest weights                     
type QBinSelection = Map TimeSig [BarRat]
        
getSel :: QBinSelection -> TimeSig -> [BarRat]
getSel s t = lookupErr "QBinSelection.getSel: " t s

-- removes all bins from an 'NSWProf' that are not specified in a 'QBinSelection'
filterBin :: Rot -> QBinSelection -> TimeSig -> NSWProf -> NSWProf 
filterBin r s ts = NSWProf . second (filterWithKey f) . nswprof

  where l = map (rotate r) . getSel s $ ts 
        
        f :: BarRat -> a -> Bool
        f k _ = k `elem` l

-- removes all bins from an 'NSWProf' that are not specified in a 'QBinSelection'
filterBin' :: Parameters -> Rot -> TimeSig -> NSWProf -> NSWProf 
filterBin' p r ts = NSWProf . second (filterWithKey f) . nswprof

  where l = map (rotate r) . pQBinSelect . getParams p $ ts 
        
        f :: BarRat -> a -> Bool
        f k _ = k `elem` l
        
-- Given a selection, time signature selects the selected bins from a 'NSWProf'
-- and returns them in a list. If the selected bin is not present in the 
-- profile 0 is returned
filterToList :: Rot -> QBinSelection -> TimeSig -> NSWProf -> [NSWeight]
filterToList r s t (NSWProf (_,p)) = map fnd . lookupErr "filterToList: " t $ s
  
    where fnd :: BarRat -> NSWeight
          -- N.B. NSWeight is a log of the SWeight, we apply laplacian 
          -- smoothing with alpha is 1, log 1 = 0. See NSWProf.normSWProfByBar
          
          -- TODO: unify the alpha parameter!
          
          fnd k = findWithDefault (NSWeight . log $ normAlpha) (rotate r k) p

-- Given a selection, time signature selects the selected bins from a 'NSWProf'
-- and returns them in a list. If the selected bin is not present in the 
-- profile 0 is returned
select :: TSParams -> Rot -> NSWProf -> [NSWeight]
select p r = filterToList' (pQBinSelect p) r 

filterToList' :: [BarRat] -> Rot -> NSWProf -> [NSWeight]
filterToList' br r (NSWProf (_,p)) = map fnd br
  
    where fnd :: BarRat -> NSWeight
          -- N.B. NSWeight is a log of the SWeight, we apply laplacian 
          -- smoothing with alpha is 1, log 1 = 0. See NSWProf.normSWProfByBar
          
          -- TODO: unify the alpha parameter!
          
          fnd k = findWithDefault (NSWeight . log $ normAlpha) (rotate r k) p

-- | Divide a bar into /x/ equal 'BarRat'ios
stdSelection :: Int -> [BarRat]
stdSelection d = map (\n -> BarRat (n % d)) $ [0 .. pred d] 
    
--------------------------------------------------------------------------------
-- Create a QBinSelection based on maximally different bins
--------------------------------------------------------------------------------

-- | Given an IMA we can fold the analysis into profiles for all candidate time
-- signatures we expect to find. Naturally only one of these profiles matches 
-- the true time signature of the piece. The 'DiffMaps' contain two maps 
-- that contain summed profiles per time signature. The left map contains 
-- the profile that represents the true (ground truth) time signature. The 
-- right map contains a sum of all maps for witch this is not the case
type DiffMaps = (Map TimeSig NSWProf, Map TimeSig NSWProf)

-- | Add a 'NSWPStore' to a 'DiffMaps' 
toDiffMaps :: Map TimeSig Int -> DiffMaps -> NSWPStore -> DiffMaps
toDiffMaps c m = foldr doProfs m . nswps  where

  -- total number of songs in the DB used for normalisation purposes
  total = fromIntegral . M.foldr (+) 0 $ c :: NSWeight 

  doProfs :: (GTMR, Map TimeSig NSWProf) -> DiffMaps -> DiffMaps
  doProfs (GTMR tsgt _, x) d = foldrWithKey doProf d x where
    
    -- check for a ground truth match and sum the profiles accordingly
    doProf :: TimeSig ->  NSWProf -> DiffMaps -> DiffMaps
    doProf ts p (gt, rest)
      | ts == tsgt = (    insertWith (avg n)           ts p gt  , rest)
      | otherwise  = (gt, insertWith (avg (total - n)) ts p rest      )
          where n = fromIntegral $ lookupErr "toDiffMaps: " ts c :: NSWeight
          
  -- | merges two 'NSWProf's by summing its values
  avg :: NSWeight -> NSWProf -> NSWProf -> NSWProf
  avg n (NSWProf (a, x)) (NSWProf (b, new)) = 
    NSWProf (a+b, unionWith (\k l -> k + (l / n)) x new)
          
      
-- applies diff to all profiles in DiffMaps
diffs :: DiffMaps -> Map TimeSig NSWProf
diffs (gts, rests)= unionWith diff gts rests where
  
  -- calculates the absolute difference between to profiles per bin
  diff :: NSWProf -> NSWProf -> NSWProf
  diff (NSWProf (a, gt)) (NSWProf (b, rest)) 
    = NSWProf (a + b, unionWith (\x y -> abs (x - y)) gt rest)

--------------------------------------------------------------------------------
-- Create a QBinSelection based on the most heaviest bins
--------------------------------------------------------------------------------

-- NOTE: when training wget pop data the warning generated by sumNSWProf is
-- thrown regularly. I vaguely remember that this was not very harmful, but 
-- I cannot exactly recall why at the moment. Figure this out.

-- | Collects all profiles sorted by time signature in one map
sumNSWProf :: Map TimeSig NSWProf -> NSWPStore -> Either String (Map TimeSig NSWProf)
sumNSWProf m n = foldrM doProf m $ nswps n where

  -- N.B. the GTMR here comes from meter annotations stored in the MIDI data
  -- see NSWProf for more info.
  doProf :: (GTMR, Map TimeSig NSWProf) -> Map TimeSig NSWProf 
         -> Either String (Map TimeSig NSWProf)
  doProf (GTMR ts _, ps) x =   lookupE ts ps 
                           >>= \p -> return (insertWith mergeNSWProf ts p x)
                        
  -- | merges two 'NSWProf's by summing its values
  mergeNSWProf :: NSWProf -> NSWProf -> NSWProf
  mergeNSWProf (NSWProf (a, x)) (NSWProf (b, y)) = 
    NSWProf (a+b, unionWith (+) x y)

--------------------------------------------------------------------------------
-- Utilities
--------------------------------------------------------------------------------
    
-- | creates a QBinSelection on a map of averaged NSWProfiles
selectQBins :: Int -> Map TimeSig NSWProf -> QBinSelection
selectQBins bs = M.map select where
  
  select :: NSWProf -> [BarRat]
  select = sort . map fst                   -- and sort in regular order
         . take bs                          -- select 
         . sortBy (comparing (Down . snd))  -- sort by weight
         . toAscList . snd . nswprof        -- ignore the nr of bars

addBin :: BarRat -> QBinSelection -> QBinSelection
addBin b = let f x = sort $ nub (b : x) in M.map f
