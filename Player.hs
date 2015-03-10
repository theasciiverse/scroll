module Player where

import Control.Monad.State.Strict
import qualified Data.Vector.Mutable as MV
import Control.Applicative
import Data.Maybe
import Data.Char

import Types
import Level.Border

shiftBody :: Player -> Segment -> [Segment]
shiftBody p segment
	| length (playerBody p) >= playerLen p = segment : shrinkBody p
	| otherwise = segment : playerBody p

shrinkBody :: Player -> [Segment]
shrinkBody = reverse . drop 1 . reverse . playerBody

shrinkPlayer :: Player -> Player
shrinkPlayer p = p { playerBody = shrinkBody p }

-- Moves the player head and each segment up 1 space.
-- This is called when the scroll moves.
shiftPlayerUp :: M ()
shiftPlayerUp = modify $ \s -> s { player = offsetPos (id, pred) (player s) }

-- One body segment is used to go through the scroll,
-- unless the most recent segment is already inside,
dive :: Player -> Player
dive p = case playerBody p of
	(Segment _ _ InSide:_) -> p
	([_]) -> p { playerBody = shiftBody p (Segment (0,0) '?' InSide) }
	_ -> p

-- Find a starting position for the player that is
-- not occupied a letter, and from which the player can dive to the help
-- level.
--
-- The help level has a lot of whitespace in its first line, so the player
-- is put on the first line. In the unlikely event that there is no
-- suitable starting in the first line, one letter is destroyed to make
-- one.
startingPosition :: M ()
startingPosition = do
	w <- gets world
	l <- lift $ MV.read w 2
	divable <- scanv [0..MV.length l - 1] checkCanDiveTo
	usable <- scanv divable $ \p@(x,_) -> lift $ do
		c <- MV.read l x
		if isSpace c
			then checkBounded w p
			else return False
	if null usable
		then do
			let x = midpoint divable
			lift $ MV.write l x ' '
			setHeadPos (x, 2)
		else setHeadPos (midpoint usable, 2)
  where
	scanv range cond = do
		ms <- forM range $ \x -> do
			ok <- cond (x, 2)
			return $ if ok then Just x else Nothing
		return (catMaybes ms)
	midpoint [x] = x
	midpoint l = l !! pred (length l `div` 2)

-- Does not adjust the body.
setHeadPos :: Pos -> M ()
setHeadPos p = modify $ \s -> s { player = (player s) { playerHead = p } }

-- In order to be able to dive through the scroll, there needs to be a
-- bordered area waiting on the flipSide.
checkCanDive :: M Bool
checkCanDive = checkCanDiveTo =<< (playerHead <$> gets player)

checkCanDiveTo :: Pos -> M Bool
checkCanDiveTo pos = do
	w <- gets flipSide
	lift $ checkBounded w pos
	
