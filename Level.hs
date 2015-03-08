module Level where

import Level.Help
import Level.Border

import qualified Data.Vector as V

-- back is cut or padded to be same length as front
levelVectors :: [String] -> (V.Vector (V.Vector Char), V.Vector (V.Vector Char))
levelVectors front = (frontv, backv)
  where
	frontv = addBorder front
	len = V.length frontv

	backpadded = take len $ helpLevel ++ concat (cycle helpLevelPadding)
	backv = addBorder backpadded
