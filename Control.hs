module Control where

import Control.Monad.State.Strict
import UI.NCurses (Event(..), Key(..))

import Types
import Status
import Time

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
goLeft = continue

goRight :: M NextStep
goRight = continue

goUp :: M NextStep
goUp = continue

goDown :: M NextStep
goDown = continue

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
