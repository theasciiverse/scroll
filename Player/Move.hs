module Player.Move where

import Control.Monad.State.Strict
import Data.Char

import Types
import World
import Level.Border
import Player

data MoveResult
	= CannotMove
	| EscapedScroll
	| SuccessfulMove

moveOffset :: Offset -> Char -> M MoveResult
moveOffset (fx, fy) bodychar = do
	p <- gets player
	let oldpos@(x, y) = playerHead p
	let newpos@(x', y') = (fx x, fy y)
	let p' = p
		{ playerHead = newpos
		, playerBody = shiftBody p $ Segment oldpos bodychar CurrentSide
		}
	maxx <- worldWidth
	maxy <- worldHeight
	if x' < 0 || y' < 0 || x' >= maxx || y' >= maxy
		then return EscapedScroll
		else do
			c <- readWorld newpos
			if isBoundry c || not (isSpace c || isPunctuation c)
				then return CannotMove
				else do
					modify $ \w -> w { player = p' }
					return SuccessfulMove
