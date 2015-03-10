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

-- The player's final tail segment never swallows anything. If the
-- last but one segment is full, the player is too full to move forward.
--
-- The reason for keeping the last segment empty is this ensures that 
-- the player can back up out of some letters they've swallowed. If the
-- last segment had a letter in it and the player backed back so their head
-- was there, then any move from that point would re-swallow the letter,
-- and so the player could never completely undo the move and get un-stuck.
--
-- (Also, it looks better to always have a tail segment that's not
-- swallowed anything.)
checkTailFull :: M Bool
checkTailFull = do
	p <- gets player
	return $ 
		length (playerBody p) >= playerLen p &&
		isJust (segmentSwallowed (ptail p))
  where
	ptail = head . drop 1 . reverse . playerBody

moveOffset :: Offset -> Char -> M MoveResult
moveOffset (fx, fy) bodychar = do
	p <- gets player
	let oldpos@(oldx, oldy) = playerHead p
	let newpos = (fx oldx, fy oldy)
	case playerBody p of
		(s:_) | segmentPos s == newpos -> backTrack p newpos
		_ -> go p oldpos newpos =<< checkTailFull
  where
	go _ _ _ True = return TooFullToMove
	go p oldpos newpos@(x, y) False = do
		c <- readWorld newpos
		let newsegment = Segment oldpos bodychar CurrentSide (playerSwallowing p)
		let p' = p
			{ playerHead = newpos
			, playerSwallowing = if isEdible c then Just c else Nothing
			, playerBody = shiftBody p newsegment
			}
		maxx <- worldWidth
		maxy <- worldHeight
		if x < 0 || y < 0 || x >= maxx || y >= maxy
			then return EscapedScroll
			else if isBoundry c || not (isSpace c || isEdible c)
				then return CannotMove
				else do
					modify $ \w -> w { player = p' }
					return SuccessfulMove

-- A full player can only back up.
-- Doing so deletes the segment they backtrack over.
backTrack :: Player -> Pos -> M MoveResult
backTrack p newpos = case playerBody p of
	(s:rest) | segmentPos s == newpos -> do
		let p' = p
			{ playerHead = newpos
			, playerSwallowing = segmentSwallowed s
			, playerBody = rest
			}
		modify $ \w -> w { player = p' }
		return SuccessfulMove
	_ -> return TooFullToMove
