module Player.Move where

import Control.Monad.State.Strict
import Data.Char
import Data.Maybe

import Types
import World
import Level.Border
import Player

isEdible :: Char -> Bool
isEdible c = isPunctuation c || isSymbol c || isLetter c

data MoveResult
	= CannotMove
	| EscapedScroll
	| SuccessfulMove
	| TooFullToMove

moveOffset :: Offset -> Char -> M MoveResult
moveOffset (fx, fy) bodychar = do
	p <- gets player
	let oldpos@(x, y) = playerHead p
	let newpos@(x', y') = (fx x, fy y)
	c <- readWorld newpos
	let p' = p
		{ playerHead = newpos
		, playerSwallowing = if isEdible c then Just c else Nothing
		, playerBody = shiftBody p $ Segment oldpos bodychar CurrentSide (playerSwallowing p)
		}
	maxx <- worldWidth
	maxy <- worldHeight
	if x' < 0 || y' < 0 || x' >= maxx || y' >= maxy
		then return EscapedScroll
		else if isJust (playerSwallowing p')
			then return TooFullToMove
			else if isBoundry c || not (isSpace c)
				then return CannotMove
				else do
					modify $ \w -> w { player = p' }
					return SuccessfulMove
