module Control where

import Control.Monad.State.Strict
import UI.NCurses (Event(..), Key(..))

import Types
import Status
import Time
import World
import Player
import Level.Border

mainLoop :: Step
mainLoop (EventCharacter '?') = flipScroll
mainLoop (EventCharacter 'd') = flipScroll -- 'd'ive
mainLoop (EventCharacter 'Q') = checkQuit
mainLoop (EventCharacter 'h') = goLeft
mainLoop (EventCharacter 'j') = goDown
mainLoop (EventCharacter 'k') = goUp
mainLoop (EventCharacter 'l') = goRight
mainLoop (EventSpecialKey KeyLeftArrow) = goLeft
mainLoop (EventSpecialKey KeyDownArrow) = goDown
mainLoop (EventSpecialKey KeyUpArrow) = goUp
mainLoop (EventSpecialKey KeyRightArrow) = goRight
mainLoop _ = continue

continue :: M NextStep
continue = next mainLoop

background :: M NextStep -> M NextStep
background job = fork job continue

flipScroll :: M NextStep
flipScroll = do
	s <- get
	let s' = flipOver s
	put s' { player = dive (player s') }
	background $ do
		unless (scrollHasFlipped s) $
			showMessage "You dive through a crack in the scroll, to its back!"
		next $ const $
			clearMessage >> endThread
  where

goLeft :: M NextStep
goLeft = move pred id '<'

goRight :: M NextStep
goRight = move succ id '>'

goUp :: M NextStep
goUp = move id pred '^'

goDown :: M NextStep
goDown = move id succ 'v'

move :: (Int -> Int) -> (Int -> Int) -> Char -> M NextStep
move fx fy bodychar = do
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
		then escapedScroll
		else do
			c <- readWorld newpos
			if isBoundry c
				then continue
				else do
					modify $ \w -> w { player = p' }
					continue

checkQuit :: M NextStep
checkQuit = do
	showMessage "Are you sure you want to quit? [yn]"
	next $ \i -> case i of
		EventCharacter 'y' -> do
			showMessage "Bye!"
			endThread
		_ -> do
			clearMessage
			continue

gameOver :: IO ()
gameOver = putStrLn "Game Over"

escapedScroll :: M NextStep
escapedScroll = do
	showMessage "You escaped the scroll! You win!"
	next $ const endThread
