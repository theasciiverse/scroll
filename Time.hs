module Time where

import Control.Monad.State.Strict

import Types
import Status
import View

mainLoop :: Step
mainLoop 'Q' = checkQuit
mainLoop 'h' = undefined
mainLoop 'j' = undefined
mainLoop 'k' = undefined
mainLoop 'l' = undefined
mainLoop i = do
	continue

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
	
checkQuit :: M NextStep
checkQuit = do
	showMessage "Are you sure you want to quit? [yn]"
	next $ \i -> case i of
		'y' -> do
			showMessage "Bye!"
			nextStep Nothing	
		_ -> continue

gameOver :: IO ()
gameOver = putStrLn "Game Over"
