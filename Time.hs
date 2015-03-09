module Time where

import Control.Monad.State.Strict
import UI.NCurses (Event(..), Key(..))

import Types
import Status
import View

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

next :: Step -> M NextStep
next = nextStep . Just

nextStep :: Maybe Step -> M NextStep
nextStep a = do
	showHint
	showStats
	view <- lift . mkView =<< get
	return $ NextStep view a

-- Fork off a long duration job as a separate thread.
--
-- The job is the first parameter; second is the main thread.
-- The difference between the two is that when the job
-- finishes, the program doesn't quit.
--
-- The job always runs before the main thread.
fork :: M NextStep -> M NextStep -> M NextStep
fork job rest = do
	jn <- job
	rn <- rest
	runthread jn rn
  where
	runthread (NextStep _ (Just contjob)) (NextStep v (Just contr)) =
		return $ NextStep v $ Just $ \i -> do
			jn <- contjob i
			rn <- contr i
			runthread jn rn
	runthread (NextStep _ Nothing) (NextStep v (Just contr)) =
		return $ NextStep v (Just contr)
	runthread _ (NextStep v Nothing) =
		return $ NextStep v Nothing

background :: M NextStep -> M NextStep
background job = fork job continue

-- If called in the main thread, program exits.
endThread :: M NextStep
endThread = nextStep Nothing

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
