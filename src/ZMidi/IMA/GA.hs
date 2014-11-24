{-# OPTIONS_GHC -Wall                    #-}
{-# LANGUAGE MultiParamTypeClasses       #-}
{-# LANGUAGE FlexibleInstances           #-}
{-# LANGUAGE TypeSynonymInstances        #-}
module ZMidi.IMA.GA ( Entity (..)
                    , runGA
                    ) where

import ZMidi.Score.Quantise     ( QBins (..) )
import ZMidi.IMA.SelectProfBins ( QBinSelection )
import ZMidi.IMA.Rotations      ( Rot (..), RPrior (..), Rotations (..)
                                , normPriors, showRotations, stdRotations )
import ZMidi.IMA.Parameters
import ZMidi.IMA.RNSWMatch      ( avgResult, evalMeter, meterFail )
import ZMidi.IO.IMA             ( Print (..), writeRots)
import Data.Maybe               ( catMaybes )
import GA                       ( Entity(..), GAConfig (..), evolveVerbose )
import System.Random            ( Random (..), mkStdGen, getStdGen )
import ZMidi.IO.Common          ( mapDir )
import ZMidi.IMA.PDF            ( IMAPDF )
import Control.Arrow            ( second )

--------------------------------------------------------------------------------
-- GA configuration
--------------------------------------------------------------------------------

runGA :: QBins -> QBinSelection -> [IMAPDF] -> FilePath -> FilePath -> IO ()
runGA qb sel pdfs out dir = 
  do let cfg = GAConfig 
                 100 -- population size
                 25  -- archive size (best entities to keep track of)
                 120  -- maximum number of generations
                 0.7 -- crossover rate (% of entities by crossover)
                 0.2 -- mutation rate (% of entities by mutation)
                 0.2 -- parameter for crossover (% of split points)
                 0.2 -- parameter for mutation (% of replaced rotations)
                 True -- whether or not to use checkpointing
                 False -- don't rescore archive in each generation

         -- g = mkStdGen 0 -- random generator

     g <- getStdGen
     -- Do the evolution!
     -- Note: if either of the last two arguments is unused, just use () as a value
     -- evolveVerbose :: StdGen -> GAConfig -> QBins 
     --               -> (QBinSelection, [IMAPDF], FilePath)
     es <- evolveVerbose g cfg qb (sel,pdfs, dir)
     let (s,r) = head es :: (Maybe Double, Rotations)
     
     writeRots out r
     
     putStrLn $ "best entity (GA): \n" ++ (showRotations r)
     putStrLn $ "score: " ++ show s

--------------------------------------------------------------------------------
-- GA instances
--------------------------------------------------------------------------------

newtype EvolvedBinsSelect = EBS Parameters deriving (Read, Show, Ord, Eq)

newtype MinSize = MinSize Int
newtype MaxSize = MaxSize Int

instance Entity EvolvedBinsSelect Double FilePath (MinSize, MaxSize) IO where
  
  genRandom _pool seed = undefined

  crossover _pool par seed a b = undefined

  mutation _pool par seed e = undefined

  score fp e = undefined

  showGeneration gi (_,archive) = undefined
  
  
instance Entity Rotations Double (QBinSelection, [IMAPDF], FilePath) QBins IO where
  genRandom _pool seed = return . normPriors . randBinPrior seed $ stdRotations 

  crossover _pool par seed a b = return . Just $ mixRotations seed par a b

  mutation _pool par seed e = return . Just $ replaceRotations seed par e

  score (sel, pdfs, dirfp) e = 
    do d <- undefined --  mapDir (readMatchPutLn None sel pdfs e Nothing) dirfp 
       let s = meterFail . avgResult . evalMeter . concat . catMaybes $ d
       s `seq` print s
       return (Just s)

  showGeneration gi (_,archive) = 
    let (Just fitness, e) = head archive
    in  "best entity (gen. "  ++ show gi ++ "): " ++ (showRotations e) 
                              ++ " [fitness: " ++ show fitness ++ "]"
          
      

--------------------------------------------------------------------------------
-- GA helper functions
--------------------------------------------------------------------------------

randBinPrior :: Int -> Rotations -> Rotations
randBinPrior s (Rotations d t) = Rotations (zipWith f d          b) 
                                           -- this should be safe because d is
                                           -- generally smaller than 10
                                           (zipWith f t (drop 21 b)) 
  where b = map toOneZero . randoms . mkStdGen $ s
        f x p = second (const p) x

-- | Randomly mixes two lists. The first argument is the seed, the second
-- argument is the (approximate) percentage of values from the second list
mixList :: Int -> Float -> [a] -> [a] -> [a]
mixList seed p a b = zipWith3 select (randBool seed p) a b
  where select :: Bool -> a -> a -> a
        select rand x y | rand      = x
                        | otherwise = y
  
mixRotations :: Int -> Float -> Rotations -> Rotations -> Rotations
mixRotations seed p (Rotations da ta) (Rotations db tb) = 
  normPriors $ Rotations (mixList seed p da db) (mixList seed p ta tb)
   

replaceRotations :: Int -> Float -> Rotations -> Rotations
replaceRotations seed p (Rotations d t) = 
  normPriors $ Rotations (replace s1 s2 d) (replace s3 s4 t)

    where -- create new random seeds 
          (s1:s2:s3:s4:_) = randoms . mkStdGen $ seed
          f = map toOneZero . randoms . mkStdGen -- new random priors
        
          replace :: Int -> Int -> [(Rot, RPrior)] -> [(Rot, RPrior)]
          replace sa sb r = let (rs, ps) = unzip r
                            in zip rs (mixList sa p ps (f sb))

toOneZero :: Fractional a => Bool -> a
toOneZero True  = 1.0
toOneZero False = 0.0

-- | Generates a random list of booleans. The first argument is
-- the seed, the second argument is the (approximate) proportion
-- of True values
randBool :: Int -> Float -> [Bool]
randBool seed p = map toBool . randoms . mkStdGen $ seed
  where k = round (1 / p)
        
        toBool :: Int -> Bool 
        toBool s = s `mod` k == 0
    
-- mapWithRand :: Int -> (Int -> a -> b) -> Map k a -> Map k b
-- mapWithRand seed f = snd . mapAccum apply (mkStdGen seed)

  -- where -- apply :: RandomGen g => g -> a -> (g, b)
        -- apply g x = let (r, g') = random g in (g', f r x)
