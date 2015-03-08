module Display where

import Control.Monad.State.Strict
import qualified Data.Vector.Mutable as V

import Types

displayView :: S -> IO ()
displayView s = do
	let yv = world s
	forM_ (vecitems yv) $ \l -> do
		xv <- V.read yv l
		forM_ (vecitems xv) $ \c -> do
			putChar =<< V.read xv c
		putChar '\n'
	print $ messages s
  where
	vecitems v = [0 .. (V.length v - 1)]
