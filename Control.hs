module Control where

import Control.Monad.State.Strict
import UI.NCurses (Event(..), Key(..))
import Data.Char

import Types
import Status
import Time
import World
import Player
import Level.Border
import Peruser

mainLoop :: Step
mainLoop (EventCharacter '?') = showHelp
mainLoop (EventCharacter 'd') = diveIn
mainLoop (EventCharacter 'Q') = checkQuit
mainLoop (EventCharacter 'h') = goLeft
mainLoop (EventCharacter 'j') = goDown
mainLoop (EventCharacter 'k') = goUp
mainLoop (EventCharacter 'l') = goRight
mainLoop (EventCharacter '.') = continue -- waste time
mainLoop (EventSpecialKey KeyLeftArrow) = goLeft
mainLoop (EventSpecialKey KeyDownArrow) = goDown
mainLoop (EventSpecialKey KeyUpArrow) = goUp
mainLoop (EventSpecialKey KeyRightArrow) = goRight
mainLoop _ = ignore

-- Does not step time
ignore :: M NextStep
ignore = next mainLoop

-- Does step time
continue :: M NextStep
continue = runPeruser =<< next mainLoop

background :: M NextStep -> M NextStep
background job = fork job continue

showHelp :: M NextStep
showHelp = go =<< checkCanDive
  where
	go True = diveIn
	go False = do
		modify $ \s -> s { helpShown = True }
		showMessage "Somewhere around here is a hole, to dive through to the back of the scroll. Now, where did it go?"
		ignore

diveIn :: M NextStep
diveIn = go =<< checkCanDive
  where
	go True = do
		s <- get
		let s' = flipOver s
		put s' { player = dive (player s'), helpShown = True }
		background $ do
			unless (helpShown s) $
				showMessage "You dive through a crack in the scroll, to its back!"
			next $ const $
				clearMessage >> endThread
	go False = do
		showMessage "No holes here in the scroll."
		ignore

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
			if isBoundry c || not (isSpace c || isPunctuation c)
				then ignore
				else do
					modify $ \w -> w { player = p' }
					continue

checkQuit :: M NextStep
checkQuit = do
	immediateMessage "Are you sure you want to quit? [yn]"
	next $ \i -> case i of
		EventCharacter 'y' -> do
			showMessage "Bye!"
			endThread
		_ -> do
			clearMessage
			ignore

gameOver :: IO ()
gameOver = putStrLn "Game Over"

escapedScroll :: M NextStep
escapedScroll = do
	showMessage "You escaped the scroll! You win!"
	next $ const endThread
