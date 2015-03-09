module Status where

import Control.Monad
import Control.Monad.State.Strict
import Data.Char

import Types
import World
import Utility.Percentage

-- The string will be truncated at the edge of the scroll.
stringAt :: Pos -> String -> M ()
stringAt (x, y) s = do
	w <- worldWidth
	let maxsz = w - 3 - x
	let s' = map underline $ take maxsz s
	forM_ [0..length s' - 1] $ \n -> do
		writeWorld (x + n, y) (s' !! n)
   where
 	underline c
		| isSpace c = '_'
		| otherwise = c

-- Shows a message in the scroll end cap. Only 1 message
-- can display at a time, and overly long messages will be truncated
-- to fit.
showMessage :: String -> M ()
showMessage msg = do
	y <- worldHeight
	stringAt (4, y - 1) (msg ++ repeat ' ')

-- Displays stats (currently, only player depth percent), in
-- scroll top cap, upper left.
showStats :: M ()
showStats = do
	s <- get
	let (_, y) = playerHeadPos $ player s
	stringAt (6, 0) (show y)

-- Updates the scroll top cap, right hand side, to say
-- "?:help" if the user has never flipped the scroll before,
-- or "f:flip" if they have.
showFlip :: M ()
showFlip = do
	s <- get
	writeFlip $ 
		if scrollHasFlipped s
			then "f:flip"
			else "?:help"

hideFlip :: M ()
hideFlip = writeFlip (replicate flipSz ' ')

writeFlip :: String -> M ()
writeFlip s = do
	x <- flipOffset
	stringAt (x, 0) s

flipSz :: Int
flipSz = length "f:flip"

flipOffset :: M Int
flipOffset = do
	w <- worldWidth
	return $ w - 4 - flipSz - 2
