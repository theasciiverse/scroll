module Player where

import Types

shiftBody :: Player -> Segment -> [Segment]
shiftBody p segment
	| length (playerBody p) >= playerLen p = segment : shrinkBody p
	| otherwise = segment : playerBody p

shrinkBody :: Player -> [Segment]
shrinkBody = reverse . drop 1 . reverse . playerBody

shrinkPlayer :: Player -> Player
shrinkPlayer p = p { playerBody = shrinkBody p }

-- One body segment is used to go through the scroll,
-- unless the most recent segment is already inside,
dive :: Player -> Player
dive p = case head (playerBody p) of
	Segment _ _ InSide -> p
	_ -> p { playerBody = shiftBody p (Segment (0,0) '?' InSide) }

-- Find a starting position for the player that is
-- not in a letter, and from which the player can dive to the help level.
--
-- The help level has a lot of whitespace in its first line, so the player
-- is put on the first line. In the unlikely event that there is no
-- suitable starting in the first line, one letter is destroyed to make
-- one.
startingPosition :: M ()
startingPosition = return ()
