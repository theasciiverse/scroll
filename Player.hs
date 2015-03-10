module Player where

import Control.Monad.State.Strict
import qualified Data.Vector.Mutable as MV
import Control.Applicative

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

-- Find a starting position for the player that is
-- not in a letter, and from which the player can dive to the help level.
--
-- The help level has a lot of whitespace in its first line, so the player
-- is put on the first line. In the unlikely event that there is no
-- suitable starting in the first line, one letter is destroyed to make
-- one.
startingPosition :: M ()
startingPosition = return () -- TODO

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

-- In order to be able to dive through the scroll, there needs to be a
-- bordered area waiting on the flipSide.
--
-- To check for such an area, examine the line where the player will come
-- out, and see if the player's location on it is bounded on the left and
-- right by border material.
checkCanDive :: M Bool
checkCanDive = do
	(x,y) <- playerHead <$> gets player
	w <- gets flipSide
	lift $ do
		l <- MV.read w y
		c <- MV.read l x
		if isBoundry c
			then return False
			else do
				let len = MV.length l - 1
				ok <- searchBoundry x l succ len
				if ok
					then searchBoundry x l pred len
					else return False
  where
	searchBoundry x l f len =
		let x' = f x
		in if x' <= len && x' >= 0
			then do
				c <- MV.read l x'
				if isBoundry c
					then return True
					else searchBoundry x' l f len
			else return False
