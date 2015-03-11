import Control.Monad.ST
import Control.Monad.State.Strict
import UI.NCurses (Curses, screenSize, Event(..))
import System.Environment

import Types
import Setup
import Control
import Curses
import Level
import Rand
import Unicode
import qualified Level.File
import qualified Level.Coleridge

usage :: IO a
usage = error "usage: scroll [-rN] [filename]"

main :: IO ()
main = do
	primeUnicodeTable
	(rand, args) <- liftIO $ getRand =<< getArgs
	level <- liftIO $ getLevel rand args
	if emptyLevel level
		then putStrLn "Game Over"
		else inCurses $ \palette -> do
			(ymax, _) <- screenSize
			s <- liftIO $ stToIO $ makeWorld level ymax rand
			run s mainLoop EventResized palette

run :: S -> Step -> Event -> Palette -> Curses ()
run s step input palette = do
	(NextStep view n, s') <- liftIO $ stToIO $ flip runStateT s $
		step input
	event <- displayView view palette
	maybe (return ()) (\a' -> run s' a' event palette) n

getLevel :: Rand -> [String] -> IO Level
getLevel r [] = return $ Level.Coleridge.level r
getLevel r (f:[]) = Level.File.level r f
getLevel _ _ = usage
