{-# OPTIONS_GHC -Wall                    #-}
{-# LANGUAGE MultiParamTypeClasses       #-}
{-# LANGUAGE FlexibleInstances           #-}
{-# LANGUAGE TypeSynonymInstances        #-}
module ZMidi.IMA.GA ( Entity (..)
                    -- , runGA
                    , evolveQBinSel
                    ) where

import ZMidi.Score.Datatypes    ( TimeSig, BarRat (..) )
import ZMidi.Score.Quantise     ( QBins (..) )
import ZMidi.IMA.SelectProfBins ( QBinSelection, stdSelection )
import ZMidi.IMA.Rotations      ( Rot (..), RPrior (..), Rotations (..)
                                , normPriors, showRotations, stdRotations
                                , noRotations )
import ZMidi.IMA.Parameters
import ZMidi.IMA.RNSWMatch      ( avgResult, evalMeter, meterFail, toRotations )
import ZMidi.IMA.PDF            ( toIMAPDF )
import ZMidi.IMA.Constants
import ZMidi.IO.IMA             ( Print (..), writeJSON, readMatchPutLn
                                , countMeters, writeCSVHeader, exportCSVProfs
                                , trainRotPrior )
import ZMidi.IO.RScript         ( fitMeter )

import Data.Maybe               ( catMaybes )
import Data.List                ( sort, nub, genericLength, intercalate )
import Data.Map                 ( Map, insert, elems, singleton, (!), empty
                                , mapWithKey, keys, fromList )
import Data.Traversable         ( sequenceA )
import qualified Data.Map as M  ( filter, map )
import GA                       ( Entity(..), GAConfig (..), evolveVerbose )
import System.Random            
import ZMidi.IO.Common          ( mapDir, foldrDir, mapDir_ )
import ZMidi.IMA.PDF            ( IMAPDF )
import Control.Arrow            ( second )
import Control.Monad            ( when )
import Control.Concurrent.ParallelIO  ( parallel )
--------------------------------------------------------------------------------
-- GA configuration
--------------------------------------------------------------------------------
{-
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
-}
-- very similar to ZMidi.IO.IMA.train
evolveQBinSel :: FilePath -> FilePath -> IO ()
evolveQBinSel d o = 

  do let csv = "tmp.GA.export.csv"
         -- replace by CLI parameter
         rs  = "R-Scripts//FitGaus.R"
         ff  = "evolve.final.fit.json"
         -- TODO move config to Constants module
         cfg = GAConfig 
                 100  -- population size
                 25  -- archive size (best entities to keep track of)
                 100  -- maximum number of generations
                 0.5 -- crossover rate (% of entities by crossover)
                 0.2 -- mutation rate (% of entities by mutation)
                 0.1 -- parameter for crossover (% of split points)
                 0.1 -- parameter for mutation (% of replaced rotations)
                 True -- whether or not to use checkpointing
                 False -- don't rescore archive in each generation

     g <- getStdGen

     -- Count the meters 
     n <- foldrDir countMeters empty d >>= return . M.filter (> minNrOfProfs)
     
     -- export the profiles for the dataset given a bin selection
     -- writeCSVHeader csv >> mapDir_ (exportCSVProfs csv) d
     

     g <- getStdGen
     
     es <- evolveVerbose g cfg (MinSize 3,MaxSize 12,n,keys n,csv) (d,csv)
     let (s,EBS p) = head es :: (Maybe Double, EvolvedQBS)
         sel = fromList p
     
     fit <- sequenceA (mapWithKey (fitMeter ff rs csv) sel) 
     
         -- convert the data into TimeSig dependent parameter sets
     let tsps = toTSParams n sel fit 
         tmp  = Parameters stdRotations tsps

     -- estimate the best rotations based on which rotations predict
     -- the meter best on the corpus as a whole
     r <- foldrDir (trainRotPrior tmp) (empty, empty) d  
            >>= return . toRotations
     
     -- wrap all trained information data in Parameters datatype
     writeJSON o $ Parameters r tsps
     putStrLn ("written parameters to: " ++ o)

     -- putStrLn $ "best entity (GA): \n" ++ (summary p)
     -- putStrLn $ "score: " ++ show s
     
     
--------------------------------------------------------------------------------
-- GA instances
--------------------------------------------------------------------------------

newtype EvolvedQBS = EBS [(TimeSig, [BarRat])] deriving (Read, Show, Ord, Eq)

instance Read BarRat where readsPrec _ = undefined

instance Entity EvolvedQBS Double (FilePath, FilePath) (MinSize, MaxSize, Map TimeSig Int, [TimeSig], FilePath) IO where
  
  genRandom (mn,mx,n,ts,csv) sd = return . EBS $ zipWith genEBS (randoms . mkStdGen $ sd) ts 
  
    where genEBS :: Int -> TimeSig -> (TimeSig, [BarRat])
          genEBS s ts = (ts, randSelect (mn,mx) s . stdSelection $ 24)
       
  crossover (mn,mx,n,ts,csv) par sd (EBS a) (EBS b) = return . Just . EBS $ zipWith3 crossEBS (randoms . mkStdGen $ sd) a b
    
    where crossEBS :: Int -> (TimeSig, [BarRat]) -> (TimeSig, [BarRat]) -> (TimeSig, [BarRat])
          crossEBS s (ta, a) (tb, b) 
            | ta /= tb  = error "timesig mismatch"
            | otherwise = let (s1:s2:_) = randoms . mkStdGen $ s
                          in (ta, randSelect (mn,mx) s2 . nub $ (a ++ takeRandPerc s1 par b))
            
  mutation pool par sd (EBS e) = return . Just . EBS $ zipWith mutEBS (randoms . mkStdGen $ sd) e
     
    where mutEBS :: Int -> (TimeSig, [BarRat]) -> (TimeSig, [BarRat])
          mutEBS i (ts, x) = 
            let (s1:s2:_) = randoms . mkStdGen $ i
                l = length x
                n = round (fromIntegral l * par)
                a = takeRand s1 n . stdSelection $ 24
            in (ts, randSelect (MinSize (l-n), MaxSize (l+n)) s2 . nub $ (x ++ a))
    
  score (dir,csv) e =     
      do p <- toParameters e
         d <- mapDir (readMatchPutLn None p Nothing) dir 
         let s = meterFail . avgResult . evalMeter . concat . catMaybes $ d
         s `seq` print s
         -- putStrLn (summary p)
         return (Just s)
  
    where toParameters :: EvolvedQBS -> IO Parameters
          toParameters(EBS e) = 
            do let -- this is a hacky but unimportant seed only to generate 
                   -- unique filenames
                   ss = randoms . mkStdGen . sum . map (length . snd) $ e
                   p  = repeat (1 / genericLength e )
               tp <- parallel $ zipWith3 toTSParam ss e p
               return $ Parameters noRotations tp
                                        
          toTSParam :: Int -> (TimeSig, [BarRat]) -> Double -> IO TSParams
          toTSParam i (ts, e) p = 
            do let f = "tmp\\cross." ++ (takeRand i 8 ['a' ..'z']) ++ ".json" 
               fit <- fitMeter f "R-Scripts\\FitGaus.R" csv ts e
               return $ TSParams ts e fit (toIMAPDF fit) p
  


  showGeneration gi (_,archive) = 
    let (Just fitness, e) = head archive
    in  "best entity (gen. "  ++ show gi ++ "):\n" ++ (printEBS e) 
                              ++ "\n[fitness: " ++ show fitness ++ "]"


-- | Prints a summary of a 'EvolvedQBS' type
printEBS :: EvolvedQBS -> String
printEBS (EBS e) = intercalate "\n" . map prnt $ e where

  prnt :: (TimeSig, [BarRat]) -> String
  prnt (ts, b) = show ts ++ ": " ++ show (map barRat b)
                              
   {- 
  
-- Creates a crossover of two QBinSelections  
crossQBS :: (MinSize, MaxSize, Map TimeSig Int, FilePath) -> Int 
         -> EvolvedQBS -> EvolvedQBS -> IO (Maybe EvolvedQBS)
crossQBS (mn,mx,_,csv) seed a b = do let sds = randoms . mkStdGen $ seed
                                     p <- crossTSP sds (getTSParams a) (getTSParams b)
                                     return . Just . EBS $ Parameters noRotations p

  where crossTSP :: [Int] -> [TSParams] -> [TSParams] -> IO [TSParams]
        crossTSP z x y = parallel $ zipWith3 doCross z x y

        doCross :: Int -> TSParams -> TSParams -> IO TSParams
        doCross sd p q = 
          do when (pTimeSig p /= pTimeSig q) (error "doCross: Timesig mismatch")
             let ts = pTimeSig p
                 s  = randSelect (mn,mx) sd $ nub (pQBinSelect p++pQBinSelect q)
                 f = "tmp\\cross." ++ (takeRand sd 8 ['a' ..'z']) ++ ".json"  
             fit <- fitMeter f "R-Scripts\\FitGaus.R" csv ts s
             return $ TSParams ts s fit (toIMAPDF fit) (pTSPrior p)


mutQBS :: (MinSize, MaxSize, Map TimeSig Int, FilePath) -> Float -> Int 
         -> EvolvedQBS -> IO (Maybe EvolvedQBS)
mutQBS (_,_,_,csv) p sd a =     
        parallel ( zipWith mutTSP (randoms . mkStdGen $ sd) (getTSParams a))
        >>= return . Just . EBS . Parameters noRotations 

    where mutTSP :: Int -> TSParams -> IO TSParams
          mutTSP i (TSParams ts x _ _ pr) = 
            do let (s1:s2:_) = randoms . mkStdGen $ i
                   l = length x
                   n = round (fromIntegral l * p)
                   a = takeRand s1 n . stdSelection $ 24
                   s = randSelect (MinSize (l-n), MaxSize (l+n)) s2 
                     . nub $ (x ++ a)
                   f = "tmp\\mutate." ++ (takeRand s2 8 ['a' ..'z']) ++ ".json"  
               fit <- fitMeter f "R-Scripts\\FitGaus.R" csv ts s
               return $ TSParams ts s fit (toIMAPDF fit) pr

  
--------------------------------------------------------------------------------
-- Rotations
--------------------------------------------------------------------------------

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
-}
--------------------------------------------------------------------------------
-- General randomization functions
--------------------------------------------------------------------------------


newtype MinSize = MinSize Int
newtype MaxSize = MaxSize Int

randSelect :: Ord a => (MinSize, MaxSize) -> Int -> [a] -> [a]
randSelect (MinSize mn, MaxSize mx) seed = takeRand s2 n
  where (n,g) = randomR (mn, mx) . mkStdGen $ seed
        s2    = fst . random $ g
    

    
-- | Randomly mixes two lists. The first argument is the seed, the second
-- argument is the (approximate) percentage of values from the second list
mixList :: Int -> Float -> [a] -> [a] -> [a]
mixList seed p a b = zipWith3 select (randBool seed p) a b
  where select :: Bool -> a -> a -> a
        select rand x y | rand      = x
                        | otherwise = y

-- | Generates a random list of booleans. The first argument is
-- the seed, the second argument is the (approximate) proportion
-- of True values
randBool :: Int -> Float -> [Bool]
randBool seed p = map toBool . randoms . mkStdGen $ seed
  where k = round (1 / p)
        
        toBool :: Int -> Bool 
        toBool s = s `mod` k == 0
    
-- | takes a random portion of the elements, first argument is the seed
takeRandPerc :: Ord a => Int -> Float -> [a] -> [a]
takeRandPerc seed p l = let n = round $ genericLength l * p 
                        in takeRand seed n l
 
-- | takes a n random elements, first argument is the seed
takeRand :: Ord a => Int -> Int -> [a] -> [a]
takeRand seed n = sort . take n . fst . fisherYates (mkStdGen seed) 
 
-- | The Fisher-Yates shuffle algorithm. See for more info: 
-- http://en.wikipedia.org/wiki/Fisher%E2%80%93Yates_shuffle
-- Copied from https://www.haskell.org/haskellwiki/Random_shuffle 
fisherYates :: RandomGen g => g -> [a] -> ([a], g)
fisherYates gen [] = ([], gen)
fisherYates gen l = 
  toElems $ foldl fisherYatesStep (initial (head l) gen) (numerate (tail l))
  where
    toElems (x, y) = (elems x, y)
    numerate = zip [1..]
    initial x gen = (singleton 0 x, gen)

fisherYatesStep :: RandomGen g => (Map Int a, g) -> (Int, a) -> (Map Int a, g)
fisherYatesStep (m, gen) (i, x) = ((insert j x . insert i (m ! j)) m, gen')
  where
    (j, gen') = randomR (0, i) gen
