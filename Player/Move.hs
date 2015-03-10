module Player.Move where

import Control.Monad.State.Strict
import Data.Char
import Data.Maybe

import Types
import World
import Level.Border
import Player
import Status
import Unicode

isEdible :: Char -> Bool
isEdible c = isPunctuation c || isSymbol c || isLetter c

-- If the last but one segment is full, the player is too full to move
-- forward.
checkTailFull :: M Bool
checkTailFull = do
	p <- gets player
	return $ 
		length (playerBody p) >= playerLen p &&
		isJust (segmentSwallowed (ptail p))
  where
	ptail = head . drop 1 . reverse . playerBody

data MoveResult
	= CannotMove
	| EscapedScroll
	| SuccessfulMove
	| TooFullToMove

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
					when (isEdible c && not (spellCaster p)) $
						showMessage $ "Swallowed " ++ unicodeCharDesc c
					return SuccessfulMove

-- A full player can only back up.
-- Doing so deletes the segment they backtrack over,
-- and anything that was in that segment is moved to
-- their mouth.
--
-- However, if the segment is the only segment, anything it
-- contains is ignored. This handles a case where the last but one segment
-- was full, and then the last segment got destroyed. In this case,
-- the player should be able to back up over the new final segment, and then
-- away from it, without getting stuck on that it contained.
backTrack :: Player -> Pos -> M MoveResult
backTrack p newpos = case playerBody p of
	(s:rest) | segmentPos s == newpos -> do
		let p' = p
			{ playerHead = newpos
			, playerSwallowing = 
				if null rest
					then Nothing
					else segmentSwallowed s
			, playerBody = rest
			}
		modify $ \w -> w { player = p' }
		return SuccessfulMove
	_ -> return TooFullToMove

diveThrough :: M Bool
diveThrough = go =<< checkCanDive
  where
	go False = unable "No holes here in the scroll."
	go True = do
		p <- gets player
		if toofull p
			then unable "You're too full of letters to squeeze through!"
			else do
				s <- get
				let s' = flipOver s
				put s' { player = dive (player s') }
				return True

	toofull p = any (isJust . segmentSwallowed) (playerBody p)
		|| isJust (playerSwallowing p)

	unable m = do
		showMessage m
		return False

-- One body segment is used to go through the scroll,
-- unless the most recent segment is already inside,
dive :: Player -> Player
dive p = case playerBody p of
	(s:_) | segmentSide s == InSide -> p
	([_]) -> p { playerBody = shiftBody p (Segment (0,0) '?' InSide Nothing) }
	_ -> p
