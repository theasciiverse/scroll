module Time where

import Control.Monad.State.Strict

import Types
import State
import View

mainLoop :: Step
mainLoop 'Q' = checkQuit
mainLoop 'h' = undefined
mainLoop 'j' = undefined
mainLoop 'k' = undefined
mainLoop 'l' = undefined
mainLoop i = do
	addMessage ("pressed " ++ show i)
	continue

continue :: M NextStep
continue = next mainLoop

next :: Step -> M NextStep
next = nextStep . Just

nextStep :: Maybe Step -> M NextStep
nextStep a = do
	(view, s) <- lift . mkView =<< get
	put s
	return $ NextStep view a
	
checkQuit :: M NextStep
checkQuit = do
	addMessage "Are you sure you want to quit? [yn]"
	next $ \i -> case i of
		'y' -> do
			addMessage "Bye!"
			nextStep Nothing	
		_ -> continue

gameOver :: IO ()
gameOver = putStrLn "Game Over"
