module Control where

import Control.Monad.State.Strict
import UI.NCurses (Event(..), Key(..))

import Types
import Status
import Time
import World
import Level.Border

mainLoop :: Step
mainLoop (EventCharacter '?') = flipScroll
mainLoop (EventCharacter 'u') = flipScroll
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
	put (flipOver s)
	background $ do
		unless (scrollHasFlipped s) $
			showMessage "You poke through a crack in the scroll, to its back!"
		next $ const $
			clearMessage >> endThread

goLeft :: M NextStep
goLeft = move pred id

goRight :: M NextStep
goRight = move succ id

goUp :: M NextStep
goUp = move id pred

goDown :: M NextStep
goDown = move id succ

move :: (Int -> Int) -> (Int -> Int) -> M NextStep
move fx fy = do
	p <- gets player
	let (x, y) = playerHeadPos p
	let newpos@(x', y') = (fx x, fy y)
	maxx <- worldWidth
	maxy <- worldHeight
	if x' < 0 || y' < 0 || x' >= maxx || y' >= maxy
		then escapedScroll
		else do
			c <- readWorld newpos
			if isBoundry c
				then continue
				else do
					let p' = p { playerHeadPos = newpos }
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
	next $ \_ -> endThread
