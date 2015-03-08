import Control.Monad.ST
import Control.Monad.State.Strict
import UI.NCurses (Curses)

import Types
import Time
import World
import Input
import Curses

main :: IO ()
main = inCurses $ do
	liftIO prepInput
	s <- liftIO $ stToIO $ makeWorld "file here"
	run s mainLoop ' '

run :: S -> Step -> Input -> Curses ()
run s a input = do
	(NextStep view n, s') <- liftIO $ stToIO $ runStateT (a input) s
	displayView view
	maybe (liftIO gameOver) (\a' -> run s' a' =<< liftIO getInput) n
