module Rand where

import System.Random
import Control.Applicative

data Rand = Rand StdGen | DefRand StdGen | NoRand

getRand :: [String] -> IO (Rand, [String])
getRand (('-':'r':s):ps) = return $ 
	case read s of
		0 -> (NoRand, ps)
		n -> (Rand (mkStdGen n), ps)
getRand ps = (,) <$> (DefRand <$> getStdGen) <*> pure ps

withStdGen :: Rand -> a -> (StdGen -> a) -> a
withStdGen NoRand d _ = d
withStdGen (Rand r) _ f = f r
withStdGen (DefRand r) _ f = f r

