module ZMidi.IMA.Constants where

import ZMidi.Score.Datatypes

--------------------------------------------------------------------------------
-- parameters
--------------------------------------------------------------------------------

-- TODO: expand this to 12/8, 7/8, and 5/4, and make a selection based on 
-- the amount of data during training

acceptedTimeSigs :: [TimeSig]
acceptedTimeSigs = [ TimeSig 2  2 0 0
                   , TimeSig 2  4 0 0
                   , TimeSig 4  4 0 0
                   , TimeSig 3  4 0 0
                   , TimeSig 5  4 0 0
                   , TimeSig 6  8 0 0 
                   , TimeSig 7  8 0 0 
                   , TimeSig 12 8 0 0 
                   ]
                   
minNrOfProfs :: Int
minNrOfProfs = 40
                   
-- TODO set alpha parameter here
normAlpha :: Double
normAlpha = 1.0

fixedProfSize :: Int
fixedProfSize = 6