import Control.Monad.ST
import Control.Monad.State.Strict
import UI.NCurses (Curses, screenSize)
import System.Environment

import Types
import Time
import World
import Input
import Curses
import Level
import Rand
import qualified Level.File
import qualified Level.Coleridge

usage :: IO a
usage = error "usage: scroll [-rN] [filename]"

main :: IO ()
main = do
	(rand, args) <- liftIO $ getRand =<< getArgs
	level <- liftIO $ getLevel rand args
	if emptyLevel level
		then gameOver
		else inCurses $ do
			(ymax, _) <- screenSize
			s <- liftIO $ stToIO $ makeWorld level ymax
			liftIO prepInput
			run s mainLoop ' '

run :: S -> Step -> Input -> Curses ()
run s a input = do
	(NextStep view n, s') <- liftIO $ stToIO $ runStateT (a input) s
	displayView view
	maybe (liftIO gameOver) (\a' -> run s' a' =<< liftIO getInput) n

getLevel :: Rand -> [String] -> IO Level
getLevel r [] = return $ Level.Coleridge.level r
getLevel r (f:[]) = Level.File.level r f
getLevel _ _ = usage
