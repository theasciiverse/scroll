module Status where

import Control.Monad
import Control.Monad.State.Strict
import Data.Char
import qualified Data.Vector.Mutable as MV
import System.Random

import Types
import World
import Rand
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

inEndCap :: Int -> String -> M ()
inEndCap x s = do
	y <- worldHeight
	stringAt (x, y-1) s

-- Shows a message in the scroll end cap. Only 1 message
-- can display at a time, and overly long messages will be truncated
-- to fit.
showMessage :: String -> M ()
showMessage msg = inEndCap 4 (msg ++ repeat ' ')

showRandomMessage :: [String] -> M ()
showRandomMessage l = do
	n <- randM $ randomR (0,length l - 1)
	showMessage (l !! n)

clearMessage :: M ()
clearMessage = showMessage ""

-- Displays stats (currently, only player depth percent), in
-- scroll end cap left side.
showStats :: M ()
showStats = do
	s <- get
	let (_, y) = playerHead $ player s
	let totallen = MV.length (world s) + MV.length (fst $ buffer s)
	let p = percentage (fromIntegral totallen) (fromIntegral y)
	x <- statOffset
	inEndCap x (showPercentage p ++ "    ")

-- Updates the scroll end cap, right hand side, with a hint.
showHint :: M ()
showHint = do
	s <- get
	writeHint $ 
		if scrollHasFlipped s
			then "d:dive"
			else "?:help"

hideHint :: M ()
hideHint = writeHint (replicate hintSz ' ')

writeHint :: String -> M ()
writeHint s = do
	x <- hintOffset
	inEndCap x s

hintSz :: Int
hintSz = length "d:dive"

hintOffset :: M Int
hintOffset = do
	x <- statOffset
	return $ x - hintSz - 2

statOffset :: M Int
statOffset = do
	w <- worldWidth
	return $ w - 4 - 2
