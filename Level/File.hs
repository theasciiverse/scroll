module Level.File (level) where

import Types
import Level.Shuffle
import Rand

import Control.Applicative

level :: Rand -> FilePath -> IO Level
level r f = do
	ls <- lines <$> readFile f
	return $ rand $ ShuffleableSection ls
  where
	rand = case r of
		Rand g -> shuffle g
		_ -> asis
