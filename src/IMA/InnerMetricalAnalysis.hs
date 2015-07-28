{-# OPTIONS_GHC -Wall                   #-}
{-# OPTIONS_GHC -fno-warn-orphans       #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
--------------------------------------------------------------------------------
-- |
-- Module      :  IMA.InnerMetricalAnalysis
-- Copyright   :  (c) 2012--2014 Utrecht University
-- License     :  LGPL-3
--
-- Maintainer  :  W. Bas de Haas <bash@cs.uu.nl>
-- Stability   :  experimental
-- Portability :  non-portable
--
-- Summary: implements the Inner Metrical Analysis model
--
-- see: Volk, Anja. "The study of syncopation using inner metric analysis:
-- Linking theoretical and experimental analysis of metre in music." Journal of
-- New Music Research 37.4 (2008): 259-273.
-- http://dx.doi.org/10.1080/09298210802680758
--------------------------------------------------------------------------------
module IMA.InnerMetricalAnalysis ( -- * Types for Local Meters
                               Time    (..)
                             , Period  (..)
                             , Len     (..)
                             , MWeight (..)
                             , SWeight (..)
                             , Options (..)
                             , MeterMap
                             , OnsetMap
                             -- * The Inner Metrical Analysis
                             , getLocalMeters
                             , getMetricWeight
                             , getMetricWeightGrid
                             , getSpectralWeight
                             -- * Utilities
                             , addMaxPerCheck
                             , showMeterMap
                             -- , toPhaseMap
                             -- , findMaxLocalMeter
                             , findMostRepPeriod
                             ) where

import Data.List                  ( foldl', nub )
import Data.IntMap.Strict         ( empty, IntMap, insert, toAscList, elems
                                  , foldrWithKey, insertWith, split, mapWithKey
                                  , filterWithKey, mapKeysMonotonic, toList )
import qualified Data.IntMap as M ( lookup, null, map, foldr, (!), null )
import Data.Vector                ( Vector, freeze, thaw, unsafeIndex )
import qualified Data.Vector as V ( fromList, toList, length, empty, replicate )
import Data.Vector.Mutable        ( MVector )
import Data.Vector.Mutable   as MV ( unsafeRead, unsafeWrite )
import Data.Foldable              ( foldrM )
import Control.Arrow              ( first )
import Control.Monad.ST           ( runST )
import Control.Monad.Primitive    ( PrimMonad (..) )
import Data.Binary                ( Binary )
import Text.Printf                ( PrintfArg )

import IMA.LocalMeter

data Options = Options { -- | minimal period
                         minPer :: Period
                         -- | optional maximal period, if Nothing is provided
                         -- halve of the maximal possible period (i.e. the 
                         -- length of the piece) will be used
                       , maxPer :: Maybe Period
                         -- | minimal local meter length, should be 2 by default
                       , minLen :: Len
                         -- | p-value, should be 2 by default
                       , pVal   :: Int
                         -- | tolerance: 0 means direct hit, 1 means that a 
                         -- match 1 frame/tick on both sides of an onset will
                         -- continue a local meter, 2 will do the same for 
                         -- 2 ticks/frames etc... 
                       , tol    :: Time
                       } deriving (Eq, Show)

--------------------------------------------------------------------------------
-- MeterMap and printing it
--------------------------------------------------------------------------------

-- | An 'OnsetMap' stores the for a particular 'Period' the starting position
-- and the 'Len'gth
type OnsetMap = IntMap Len

-- | A 'MeterMap' stores all onsets and lengths for a range of 'Period's.
type MeterMap = IntMap OnsetMap

showMeterMap :: MeterMap -> String
showMeterMap = concatMap showPer . toAscList

showPer :: (Int, OnsetMap) -> String
showPer (p, l) =  "Period: " ++ show p
               ++ concatMap (showMeter p) (toAscList l) ++ "\n"

showMeter :: Int -> (Int, Len) -> String
showMeter p (t, Len l) =
  " (onset="++ show t++ " per=" ++ show p ++ " len="++ show l ++ ")"


--------------------------------------------------------------------------------
-- Local Meters
--------------------------------------------------------------------------------

-- | Inner Metric Analysis defines the pulses of a piece of music solely on
-- the base of note onsets. The model considers all the pulses, called
-- local metres, that can overlay with each other with very different periods
-- and shifted at all phases.
getLocalMeters :: Len -> Time -> Period -> Maybe Period -> [Time] -> MeterMap
getLocalMeters _  _ _  _   []  = empty
getLocalMeters ml t mp mmx ons = scaleMeterMap mp
                            $ foldl' onePeriod empty [1, 2 .. (mx `div` mp)] where

   -- The maximal period is either given as a parameter or it is the
   mx = maybe (maxPeriod ons) id mmx :: Period
   -- normalise the onset times by dividing them by the minimum length
   ons' = divideByMinLength mp ons
   -- pre-process onsets for fast lookup
   v    = V.fromList . onsetGrid [0 .. last ons'] . addTolerance t $ ons'

   onePeriod :: MeterMap -> Period -> MeterMap
   onePeriod m p = insertMeters (factors p) m p . foldl' oneMeter empty $ ons'

     where oneMeter :: OnsetMap -> Time -> OnsetMap
           oneMeter l (Time t)
             | x >= ml && isMax p l p t x = insert t x l
             | otherwise                       =            l
                 where x = getLength v p (Time t)

-- | Calculates the default maximum period, i.e. the position of the latest
-- onset divided by two.
maxPeriod :: [Time] -> Period
maxPeriod [] = error "maxPeriod: empty list"
maxPeriod ts = Period ((time . last $ ts) `div` 2)

divideByMinLength :: Period -> [Time] -> [Time]
divideByMinLength (Period l) = map divErr  where

  divErr :: Time -> Time
  divErr (Time t) = case t `divMod` l of
                      (t',0) -> Time t'
                      _      -> error ("cannot normalise onset: " ++ show t ++
                                       " cannot be divided by "   ++ show l)

scaleMeterMap :: Period -> MeterMap -> MeterMap
scaleMeterMap (Period p) = f . M.map f where f = mapKeysMonotonic (* p)

-- | Creates a grid of 'Bool's where 'True' represents an onset and 'False'
-- no onset
--
-- >>> onsetGrid [0..10] [2,3,6,7]
-- >>> [False,False,True,True,False,False,True,True,False,False,False]
onsetGrid :: [Time] -> [Time] -> [Bool]
onsetGrid []     []     = []
onsetGrid []     os     = error ("onsetGrid: grid to small for onsets" ++ show os)
onsetGrid gs     []     = replicate (length gs) False
onsetGrid (g:gs) (o:os) | g == o = True  : onsetGrid gs    os
                        | g <  o = False : onsetGrid gs (o:os)
                        | o >  g = error "onsetGrid: non-monotone onsets"
onsetGrid _      _     = error "onsetGrid: non-monotone onsets"

-- | adds onsets that are 'Time' steps adjacent to the provided onsets. If the
-- tolerance is 1 an onset 4 will yield [3,4,5], e.g.
-- 
-- >>> map time $ addTolerance 1 [1,4,9,11]
-- >>> [0,1,2,3,4,5,8,9,10,11]
--
-- >>> map time $ addTolerance 2 [1,9,19]
-- >>> [0,1,2,3,7,8,9,10,11,17,18,19]
-- 
-- >>> map time $ addTolerance 0 [1,9,19]
-- >>> [0,9,19]
-- 
addTolerance :: Time -> [Time] -> [Time]
addTolerance t os = nub . filter g . concatMap f $ os where 
  f o = map (+ o) [negate t .. t]
  g o = o >= 0 && o <= m
  m   = maximum os


-- | Calculates the length of a local meter by projecting it forward. The
-- first argument is a vector of 'Bool's that represents the metrical grid,
-- where True represents an onset
getLength :: Vector Bool -> Period -> Time -> Len
getLength v (Period p) o = pred $ project o where

  -- cache the length of the vector
  lv = V.length v

  project :: Time -> Len
  {-# INLINE project #-}
  project (Time t) | t < lv && v `unsafeIndex` t = succ (project (Time (t + p)))
                   | otherwise                   = 0

insertMeters :: [Period] -> MeterMap -> Period -> OnsetMap -> MeterMap
insertMeters fs mm p om
  | M.null om' = mm
  | otherwise  = insert (period p) om' mm
      where om' = filterWithKey (isMaximal mm) om

            isMaximal :: MeterMap -> Int -> Len -> Bool
            isMaximal m t l = foldr isMaxInMeterMap True fs where

              isMaxInMeterMap :: Period -> Bool -> Bool
              {-# INLINE isMaxInMeterMap #-}
              isMaxInMeterMap f r = let y = period f
                                    in case M.lookup y m of
                                       Just x -> r && isMax f x p t l
                                       _      -> r

isMax :: Period -> OnsetMap -> Period -> Int -> Len -> Bool
{-# INLINE isMax #-}
isMax (Period f) m (Period pb) tb (Len lb) =
  foldrWithKey noSubSet True (subMap m tb) -- select all meters that start earlier

    where noSubSet :: Int -> Len -> Bool -> Bool
          {-# INLINE noSubSet #-}
          noSubSet ta (Len la) r =
             r && (  ta `mod` f    /= tb `mod` f       -- not in phase
                  || ta + (la * f)  < tb + (lb * pb) ) -- ends later

          subMap :: OnsetMap -> Int -> OnsetMap
          {-# INLINE subMap #-}
          subMap om t = fst $ split (succ t) om

--------------------------------------------------------------------------------
-- Inner Metrical Analysis Weights
--------------------------------------------------------------------------------

newtype SWeight = SWeight {sweight :: Integer}
                  deriving ( Eq, Show, Num, Ord, Enum, Real, Integral, Binary, PrintfArg )
newtype MWeight = MWeight {mweight :: Int}
                  deriving ( Eq, Show, Num, Ord, Enum, Real, Integral, Binary, PrintfArg )

type MWeightMap = IntMap MWeight

-- | Places the metric weights on a grid to have the same interface as
-- 'getSpectralWeights', the grid positions without an onset have weight 0.
getMetricWeightGrid :: Options -> [Time] -> [(Int, MWeight)]
getMetricWeightGrid opt ons = placeOnGrid (createGrid opt ons)
                                          (zip ons . getMetricWeight opt $ ons)
  where
    placeOnGrid :: [Int] -> [(Time, MWeight)] -> [(Int, MWeight)]
    placeOnGrid [] [] = []
    placeOnGrid (g:gd) (t@(Time o, w):ts) | g <  o = (g,0) : placeOnGrid gd (t:ts)
                                          | g == o = (g,w) : placeOnGrid gd    ts
                                          | otherwise = error "unmatched onset"
    placeOnGrid _  _  = error "placeOnGrid: asynchronous grid and onsets"

-- | Based on the detection of all local metres in a given piece a metric weight
-- for each onset is defined that reflects the amount of local metres that
-- coincide at this onset. Hence, the basic idea is similar. Onsets where many
-- pulses coincide get a greater weight than onsets where fewer pulses coincide.
-- Moreover, the intuition modelled in the metric weight is that longer
-- repetitions should contribute more weight than shorter ones.
getMetricWeight :: Options -> [Time] -> [MWeight]
getMetricWeight opt ons = elems . getMetricMap opt $ ons

getMetricMap :: Options -> [Time] -> MWeightMap
getMetricMap (Options ml mP x pv tol) ons = foldrWithKey onePeriod initMap
                                        $ getLocalMeters x tol ml mP ons where

   initMap :: MWeightMap
   initMap = foldr (\o m -> insertWith (+) o (MWeight 0) m) empty (map time ons)

   onePeriod :: Int -> OnsetMap -> MWeightMap -> MWeightMap
   onePeriod p om wm = foldrWithKey oneMeter wm om where

     oneMeter :: Int -> Len -> MWeightMap -> MWeightMap
     oneMeter t (Len l) m' = foldr addWeight m' [t, t+p .. t + (l*p)] where

       w = MWeight (l ^ pv)

       addWeight :: Int -> MWeightMap -> MWeightMap
       addWeight o m'' = w `seq` insertWith (+) o w m''

-- | The spectral weight is based on the extension of each local metre throughout
-- the entire piece.
getSpectralWeight :: Options -> [Time] -> [(Int, SWeight)]
getSpectralWeight _ []  = []
getSpectralWeight opt os =
  let grd = createGrid opt os
  in zip grd . V.toList . getSpectralVec opt os $ grd


-- | Creates a grid that to align the spectral weights to:
--
-- >>> createGrid 2 [2,6,8,12,16]
-- >>> [2,4,6,8,10,12,14,16]
--
createGrid :: Options -> [Time] -> [Int]
createGrid _          []     = []
createGrid p os = [ time (head os)
                  , (period (minPer p) + time (head os))
                  .. time (last os)
                  ]

type MVecSW m = MVector (PrimState m) SWeight

getSpectralVec :: Options -> [Time] -> [Int] -> Vector SWeight
getSpectralVec  _                 _   []   = V.empty
getSpectralVec (Options ml mP x pv tol) ons grid = runST $ (initVec >>= process >>= freeze) where

   -- the main fold that processes all meters and calculates all weights
   process :: (PrimMonad m) => MVecSW m -> m (MVecSW m)
   process v = foldrM onePeriod v . toList . getLocalMeters x tol ml mP $ ons

   -- Initialise a mutable Vector based on the grid positions
   initVec :: (PrimMonad m) => m (MVecSW m)
   initVec = thaw . V.replicate (succ . length $ grid) . SWeight $ 0

   start = head grid
   end   = last grid

   -- an indexing function mapping a grid position to its index in the MVector
   toGridIx :: Int -> Int
   {-# INLINE toGridIx #-}
   toGridIx t = (t - start) `div` (period ml)

   -- calculate the spectral onsets that belong to a local meter
   spectralGrid :: Int -> Int -> [Int]
   spectralGrid ms p = let rm = ms `mod` p
                       in dropWhile (< start) [ rm, (rm + p) .. end ]

   onePeriod :: (PrimMonad m) => (Int, OnsetMap) -> MVecSW m -> m (MVecSW m)
   onePeriod (p, om) wm = foldrM oneMeter wm . toList $ om where

     oneMeter :: (PrimMonad m) => (Int, Len) -> MVecSW m -> m (MVecSW m)
     oneMeter (t, Len l) mv = foldrM addWeight mv . spectralGrid t $ p where

       -- addWeigth is executed very often, hence we pre-compute some values
       w  = SWeight $ fromIntegral (l ^ pv)

       -- adds the spectral onsets to the weight vector
       addWeight :: (PrimMonad m) => Int -> MVecSW m -> m (MVecSW m)
       {-# INLINE addWeight #-}
       addWeight i mv' = do curW <- MV.unsafeRead mv' (toGridIx i) --no bounds checking
                            MV.unsafeWrite mv' (toGridIx i) (curW + w)
                            curW `seq` return mv'


--------------------------------------------------------------------------------
-- Utilities
--------------------------------------------------------------------------------

-- | Tests whether 'maxPeriod' is not more than 1.5 times the median or
-- less then 05 times the median of the onsets. This function can be used
-- to flag outliers as they can bias the calculation of IMA. After all, one
-- very late onset, can bias the maximal period and trigger quite a lot of
-- (useless) computation
maxPeriodTest :: [Time] -> Bool
maxPeriodTest [] = error "maxPeriodTest: empty list"
maxPeriodTest ts = let md = fromIntegral (ts !! (length ts `div` 2)) :: Float
                       mx = fromIntegral (maxPeriod ts)              :: Float
                   in (1.5 * mx) > md && (0.5 * mx) < md

-- | combines 'maxPeriodTest' with an appropriate error message
addMaxPerCheck :: [Time] -> Either String [Time]
addMaxPerCheck ts | maxPeriodTest ts = Right ts
                  | otherwise        = Left "spurious onsets found"

-- | An 'PhaseMap' aggregates the for a particular 'Period' all meters that
-- have an starting position that is in phase.
type PhaseMap = IntMap Len

-- | A 'MeterMap' stores all phases and lengths for a range of 'Period's.
type PeriodPhaseMap = IntMap PhaseMap

{-
preDomPulse :: Options -> [Time] -> PeriodPhaseMap
preDomPulse  (Options ml mP x _pv tol) ons = 
  toPhaseMap $ getLocalMeters x tol ml mP ons 

toPhaseMap :: MeterMap -> PeriodPhaseMap
toPhaseMap =  mapWithKey onePeriod where

   onePeriod :: Int -> OnsetMap -> PhaseMap
   onePeriod p om = foldrWithKey oneMeter empty om where

     oneMeter :: Int -> Len -> PhaseMap -> PhaseMap
     oneMeter t l pm = insertWith (+) (t `mod` p) l pm

findMaxLocalMeter :: PeriodPhaseMap -> (Period, Phase, Len)
findMaxLocalMeter = foldrWithKey onePeriod (0,0,0) where

  onePeriod :: Int -> PhaseMap -> (Period, Phase, Len) -> (Period, Phase, Len)
  onePeriod p m y@(_,_,l) | l == l'   = y
                          | otherwise = (Period p, Phase ph, l')

    where  (ph,l') = findMaxValuePair (-1,l) m
-}
-- | Finds the Key-Value pair with maximal value. The first argument is the
-- default pair
findMaxValuePair :: Ord a => (Int,a) -> IntMap a -> (Int, a)
findMaxValuePair a = foldrWithKey maxLen a where

  maxLen :: Ord a => Int -> a -> (Int, a) -> (Int, a)
  maxLen k a p | a > snd p = (k, a)
               | otherwise = p

-- | Returns the first element of an IntMap
mapHead :: IntMap a -> (Int, a)
mapHead m | M.null m  = error "mapHead: empty map"
          | otherwise = head . toList $ m

-- finds the most repeated period
findMostRepPeriod :: MeterMap -> (Period, Len)
findMostRepPeriod m
  | M.null m' = error "findMaxValuePair: empty map"
  | otherwise = first Period . findMaxValuePair (mapHead m') $ m'
      where m' = periodReps m

-- | Sums the length of all local meters of a given period
periodReps :: MeterMap -> IntMap Len
periodReps = M.map onePeriod where

  onePeriod ::  OnsetMap -> Len
  onePeriod  = M.foldr (+) 0

