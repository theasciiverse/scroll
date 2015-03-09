module Level where

import Level.Help
import Level.Border
import Types

import qualified Data.Vector as V
import Data.Vector ((!))

-- back is cut or padded to be same length as front
levelVectors :: Level -> (V.Vector (V.Vector Char), V.Vector (V.Vector Char))
levelVectors front = (frontv, backv)
  where
	frontv = addBorder front
	len = V.length frontv

	backpadded = take len $ helpLevel ++ concat (cycle helpLevelPadding)
	backv = padmore $ addBorder backpadded

	-- Adding border may result in back being shorter than front
	-- fix by replicating the last line from the back, with
	-- all non-border chars whited out.
	padmore v = case len - V.length v of
		n
			| n > 0 -> V.concat
				[ v
				, V.replicate n $ V.map makeempty $
					V.tail v ! 0
				]
			| otherwise -> v
	makeempty c
		| isBoundry c = c
		| otherwise = ' '

emptyLevel :: Level -> Bool
emptyLevel [] = True
emptyLevel ls = all null ls
