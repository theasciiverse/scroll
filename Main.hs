import Control.Monad.ST
import Control.Monad.State.Strict
import UI.NCurses (Curses)
import System.Environment
import Control.Applicative
import System.Random

import Types
import Time
import World
import Input
import Curses
import qualified Level.File
import qualified Level.Coleridge

usage :: IO a
usage = error "usage: scroll [-rN] [filename]"

main :: IO ()
main = do
	(rand, args) <- liftIO $ getRand =<< getArgs
	level <- liftIO $ getLevel rand args
	s <- liftIO $ stToIO $ makeWorld level
	inCurses $ do
		liftIO prepInput
		run s mainLoop ' '

run :: S -> Step -> Input -> Curses ()
run s a input = do
	(NextStep view n, s') <- liftIO $ stToIO $ runStateT (a input) s
	displayView view
	maybe (liftIO gameOver) (\a' -> run s' a' =<< liftIO getInput) n

getRand :: [String] -> IO (Maybe StdGen, [String])
getRand (('-':'r':s):ps) = return $ 
	case read s of
		0 -> (Nothing, ps)
		n -> (Just (mkStdGen n), ps)
getRand ps = (,) <$> (Just <$> getStdGen) <*> pure ps

getLevel :: Maybe StdGen -> [String] -> IO [String]
getLevel r [] = return $ Level.Coleridge.level r
getLevel r (f:[]) = Level.File.level r f
getLevel _ _ = usage
