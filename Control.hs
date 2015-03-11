module Control where

import Control.Monad.State.Strict
import UI.NCurses (Event(..), Key(..))

import Types
import Status
import Time
import Player
import Player.Move
import Peruser
import Spell

mainLoop :: Step
mainLoop (EventCharacter '?') = showHelp
mainLoop (EventCharacter 'd') = diveIn
mainLoop (EventCharacter 'Q') = checkQuit
mainLoop (EventCharacter 'h') = goLeft
mainLoop (EventCharacter 'j') = goDown
mainLoop (EventCharacter 'k') = goUp
mainLoop (EventCharacter 'l') = goRight
mainLoop (EventCharacter '.') = wait
mainLoop (EventSpecialKey KeyLeftArrow) = goLeft
mainLoop (EventSpecialKey KeyDownArrow) = goDown
mainLoop (EventSpecialKey KeyUpArrow) = goUp
mainLoop (EventSpecialKey KeyRightArrow) = goRight
mainLoop (EventCharacter c) = invokeSwallowed c
mainLoop _ = ignore

-- Does not step time
ignore :: M NextStep
ignore = next mainLoop

-- Does step time
continue :: M NextStep
continue = runPeruser =<< next mainLoop

background :: M NextStep -> M NextStep
background job = fork job continue

wait :: M NextStep
wait = continue

showHelp :: M NextStep
showHelp = do
	modify $ \s -> s { helpShown = True }
	ok <- checkCanDive
	if ok
		then go =<< diveThrough
		else do
			showMessage "Somewhere around here is a hole, to dive through to the back of the scroll. Now, where did it go?"
			ignore
  where
	go True = do
		showMessage "You dive through a crack in the scroll, to its back!"
		continue
	go False = do
		showMessage "Go back!"
		ignore

diveIn :: M NextStep
diveIn = go =<< diveThrough
  where
	go False = ignore
	go True = do
		modify $ \s -> s { helpShown = True }
		continue

goLeft :: M NextStep
goLeft = move (pred, id) '<'

goRight :: M NextStep
goRight = move (succ, id) '>'

goUp :: M NextStep
goUp = move (id, pred) '^'

goDown :: M NextStep
goDown = move (id, succ) 'v'

move :: Offset -> Char -> M NextStep
move off bodychar = go =<< moveOffset off bodychar
  where
	go CannotMove = ignore
	go EscapedScroll = escapedScroll
	go SuccessfulMove = continue
	go TooFullToMove = do
		showMessage "You're stuffed too full to move."
		ignore

invokeSwallowed :: Char -> M NextStep
invokeSwallowed c = do
	p <- gets player
	case toggleInvoke c p of
		(InvokedChar, p') -> do
			change p'
			case checkInvokedSpells p' of
				[] -> continue
				l -> do
					invoke l
					continue
		(DeInvokedChar, p') -> do
			change p'
			continue
		(NoInvoke, _) -> ignore
  where
	change p' = modifyPlayer (const p')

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

escapedScroll :: M NextStep
escapedScroll = do
	showMessage "You escaped the scroll! You win!"
	next $ const endThread
