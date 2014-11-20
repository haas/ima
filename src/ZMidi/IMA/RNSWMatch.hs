{-# OPTIONS_GHC -Wall                   #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DeriveFunctor              #-}
module ZMidi.IMA.RNSWMatch( PMatch (..)
                          , NSWDist (..)
                          , Prob (..)
                          , Result (..)
                          , meterFail
                          -- , matchNSWPStore
                          , matchNSWPStore'
                          , evalMeter
                          , avgResult
                          , pickMeters
                          , dontPickMeters
                          , pickMaxRotation
                          , toRotations
                          , RotMaps
                          , printGtPMatch
                          ) where
                       
import ZMidi.Score 
import ZMidi.IMA.SelectProfBins ( QBinSelection )
import ZMidi.IMA.Rotations      
import ZMidi.IMA.GTInfo         -- ( GTMR (..) )
import ZMidi.IMA.NSWProf        ( NSWProf, NSWPStore (..), getProf )
import ZMidi.IMA.RNSWProf       ( toDoubles, toRNSWProfWithTS, toRNSWProf )
import ZMidi.IMA.PDF            ( IMAPDF(..) )
import ZMidi.IMA.Parameters     ( Parameters (..), TSParams (..) )

import Data.List                ( intercalate, maximumBy )
import Data.Function            ( on )
import Data.Foldable            ( foldrM )
import Data.Map.Strict          ( Map, insertWith, toList )

import Text.Printf              ( printf, PrintfArg )

import GHC.Generics             ( Generic )
import Control.Arrow            ( second )
import Control.DeepSeq          ( NFData (..) )
import Control.DeepSeq.Generics ( genericRnf )

-- | Normalised spectral weights distance, obtained by matching two 'SWProf's
newtype NSWDist = NSWDist { nswdist :: Double }
                    deriving ( Eq, Show, Num, Ord, Enum, Real, Floating
                             , Fractional, RealFloat, RealFrac, PrintfArg
                             , NFData )

newtype Prob    = Prob { prob :: Double }
                    deriving ( Eq, Show, Num, Ord, Enum, Real, Floating
                             , Fractional, RealFloat, RealFrac, PrintfArg 
                             , NFData )
                             
data PMatch = PMatch {  pmTimeSig :: TimeSig
                     ,  pmatch    :: NSWDist
                     ,  pmRot     :: Rot
                     ,  pmRPrior  :: RPrior
                     ,  pmPDF     :: Double
                     ,  pmQBins   :: QBins
                     ,  pmFile    :: FilePath
                     } deriving (Eq, Generic)

instance NFData PMatch where rnf = genericRnf                     
    
instance Show PMatch where
  show (PMatch ts m r rp mpdf q fp) = 
    printf (fp ++ '\t' : show ts ++ ": %1.4f\t%1.4\tR: %d2 \tRp: %f1.4")  
            m mpdf (getNumForQBins q . rot $ r) (rprior rp)
    
  showList l s = s ++ (intercalate "\n" . map show $ l)
  
data Result a = Result { meterOk :: a
                       , rotOk   :: a
                       , bothOk  :: a
                       } deriving (Eq, Functor)

instance (PrintfArg a) => Show (Result a) where
  show (Result a b c) =  printf   "meter OK:    %.2f (%.8f)" a a 
                      ++ printf "\nrotation OK: %.2f (%.8f)" b b
                      ++ printf "\nboth OK:     %.2f (%.8f)" c c

-- | Returns 1 - the results. (It is assumed, but not checked that resultOk
-- returns the percentage of the cases in which the meter is correct)
meterFail :: Result Double -> Double
meterFail r = 1.0 - meterOk r

-- NOTE: We currently simply calculate the averages, we should also explore
-- if other evaluation metrics are used in the literature.

-- | aggregates a list of results
avgResult :: [Result Bool] -> Result Double
avgResult l = ap (/) (foldr step (Result 0 0 0) l) (Result len len len)

  where len = fromIntegral . length $ l :: Double

        step :: Result Bool -> Result Double -> Result Double
        step a b = ap (+) (fmap toInt a) b

        toInt :: Bool -> Double
        toInt True = 1.0
        toInt _    = 0.0

ap :: (a -> b -> c) -> Result a -> Result b -> Result c
ap f (Result a1 b1 c1) (Result a2 b2 c2) = Result (f a1 a2) (f b1 b2) (f c1 c2)
  
evalMeter :: [(GTMR, PMatch)] ->  [Result Bool]
evalMeter = map eval where

  eval :: (GTMR, PMatch)-> Result Bool
  eval (GTMR ts r, m) = let rt = pmTimeSig m == ts
                            rr = pmRot m == r
                        in Result rt rr (rt && rr)

  
-- | Picks the best matching profile
pickMeters :: [(GTMR, [PMatch])] -> [(GTMR, PMatch)]
pickMeters = map (second (maximumBy (compare `on` pmatch)))

-- | Copies the TimeSig for every Match for printing
dontPickMeters :: [(GTMR, [PMatch])] -> [(GTMR, PMatch)]
dontPickMeters = concatMap f 
  where f (t, ms) = map (\x -> (t, x)) ms

-- intermediate data type for storing maximal rotations of 
-- duple (left) and triple (right) metres
type RotMaps = (Map Rot RPrior, Map Rot RPrior)
  
-- | Given a list of matched results, we look rotation that yielded the best
-- result using the time signature annotated in the data.
pickMaxRotation :: [(GTMR, [PMatch])] -> RotMaps -> Either String RotMaps
pickMaxRotation d m = mapM (fmap pick . filtr) d >>= foldrM toRot m 

  where -- picks the maximum rotation (like pickMeters)
        pick :: (TimeSig, [PMatch]) -> (TimeSig, Rot)
        pick (t, ms) = (t, pmRot $ maximumBy (compare `on` pmatch) ms)

        -- filter all rotations that do not match the gt        
        filtr :: (GTMR, [PMatch]) -> Either String (TimeSig,[PMatch])
        filtr (GTMR t _, ms) = case filter (\p -> pmTimeSig p == t) $ ms of
          [] -> Left  ("TimeSignature not supported " ++ show t)
          x  -> Right (t,x)
        
        toRot :: (TimeSig, Rot) -> RotMaps -> Either String RotMaps
        toRot (ts,r) (d,t) = case toMeterKind ts of
          Duple  -> return (insertWith (+) r (RPrior 1) d, t)
          Triple -> return (d, insertWith (+) r (RPrior 1) t)
        

toRotations :: RotMaps -> Rotations
toRotations (d,t) = normPriors $ Rotations (toList d) (toList t)
                    
  
printGtPMatch :: (GTMR, PMatch) -> String
printGtPMatch (GTMR ts r, m) = 
  let est = pmTimeSig m
      
      shwTs :: TimeSig -> String
      shwTs x = '\'' : show x ++ "\'"
  
  in intercalate "\t" [ shwTs ts
                       , shwTs est
                       , show (ts == est)
                       , printf "%.2f" (pmatch m)
                       , (show . rot $ r )
                       , (show . rot . pmRot $ m) 
                       , show (r == pmRot m)
                       , printf "rp:%.2f" (rprior . pmRPrior $ m)
                       , printf "m:%.2f" $ pmPDF $ m
                       , pmFile m
                       ]

-- NOTE we should add a Model parameter that selects a model in matchNSWPStore
-- We currently use two models: simple and evolved rotation
-- (see the 2/9/2014 version of the TR)

-- | Matches meter profiles
matchNSWPStore :: Rotations -> QBinSelection -> [IMAPDF] -> NSWPStore -> [(GTMR, [PMatch])]
matchNSWPStore rs s pdfs (NSWPStore q i fp) = map matchSeg i
  
  where 
        matchSeg :: (GTMR, Map TimeSig NSWProf) -> (GTMR, [PMatch])
        matchSeg (gt, x) = (gt, concatMap (matchPDF x) pdfs)
  
        -- matches a single pdf, creating the profile is independent of the 
        -- rotation and happens here
        matchPDF :: Map TimeSig NSWProf -> IMAPDF -> [PMatch]
        matchPDF ps ip = 
          let ts = pdfTimeSig ip 
              pf = getProf ps ts
          in [ getRotProb pf r ts ip | r <- getRot rs ts ]
          
        -- Calculates the match for all rotations  
        getRotProb :: NSWProf -> (Rot, RPrior) -> TimeSig -> IMAPDF -> PMatch
        getRotProb pf (r,rp) ts ip = 
          let d  = toDoubles $ toRNSWProfWithTS r ts s pf
              m  = log (pdf ip d)
              p  = NSWDist $ {-log  (pdfPrior ip)  + -} m + log (rprior rp)
              -- p  = NSWDist $ log (pdf ip d) + log (rprior rp)
          in PMatch ts p r rp m q fp


-- | Matches meter profiles
matchNSWPStore' :: Parameters -> NSWPStore -> [(GTMR, [PMatch])]
matchNSWPStore' (Parameters rs pars) (NSWPStore q i fp) = map matchSeg i
  
  where 
        matchSeg :: (GTMR, Map TimeSig NSWProf) -> (GTMR, [PMatch])
        matchSeg (gt, x) = (gt, concatMap (matchPDF x) pars)
  
        -- matches a single pdf, creating the profile is independent of the 
        -- rotation and happens here
        matchPDF :: Map TimeSig NSWProf -> TSParams -> [PMatch]
        matchPDF ps par = [ getRotProb pf r | r <- getRot rs ts ]
          where ts = pTimeSig par
                pf = getProf ps ts
          
                -- Calculates the match for all rotations  
                getRotProb :: NSWProf -> (Rot, RPrior) -> PMatch
                getRotProb pf (r,rp) = 
                  let d  = toDoubles $ toRNSWProf par r pf
                      m  = log $ pdf (pPDF par) d
                      p  = NSWDist $ log (pTSPrior par) + m + log (rprior rp)
                  in PMatch ts p r rp m q fp
  
