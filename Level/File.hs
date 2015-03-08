module Level.File (level) where

import Types
import Level.Shuffle

import System.Random
import Control.Applicative

level :: Maybe StdGen -> FilePath -> IO Level
level mr f = do
	ls <- lines <$> readFile f
	return $ maybe ls (\r -> shuffle r (ShuffleableSection ls)) mr
