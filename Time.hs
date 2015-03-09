module Time where

import Control.Monad.State.Strict
import UI.NCurses (Event(..), Key(..))

import Types
import Status
import View

mainLoop :: Step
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

next :: Step -> M NextStep
next = nextStep . Just

nextStep :: Maybe Step -> M NextStep
nextStep a = do
	showFlip
	showStats
	view <- lift . mkView =<< get
	return $ NextStep view a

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
			nextStep Nothing	
		_ -> do
			clearMessage
			continue

gameOver :: IO ()
gameOver = putStrLn "Game Over"
