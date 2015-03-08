{-# LANGUAGE RankNTypes #-}

module World where

import Control.Monad.ST
import Control.Monad.State.Strict
import qualified Data.Vector.Mutable as V
import Control.Applicative
import Data.Default

import Types

-- Creates a new game world.
makeWorld :: ([String], [String]) -> ST RealWorld S
makeWorld (front, back) = execStateT go =<< S
	<$> V.new nlines
	<*> V.new nlines
	<*> pure []
	<*> pure def
  where
	ncolumns = 100
	nlines = 100 -- todo: base on front
	go = withS $ \s -> 
		forM_ [0..nlines-1] $ \y -> do
			wxv <- V.new ncolumns
			V.set wxv ' '
			-- todo use str
			forM_ [0..100-1] $ \n ->
				V.write wxv n (head $ show n)
			V.write (world s) y wxv

			-- todo place player at a reasonable starting spot

-- Writes a Char to a position in the world.
writeWorld :: Pos -> Char -> M ()
writeWorld = writeS withWorld

-- Reads a Char from a position in the world.
readWorld :: Pos -> M Char
readWorld = readS withWorld

withWorld :: (World -> ST RealWorld a) -> M a
withWorld = withS . (. world)

withS :: (S -> ST RealWorld a) -> M a
withS a = lift . a =<< get

writeS :: forall a. ((Vec2 a -> ST RealWorld ()) -> M ()) -> Pos -> a -> M ()
writeS m (x, y) v = m $ \yv -> do
	xv <- V.read yv y
	V.write xv x v

readS :: forall a. ((Vec2 a -> ST RealWorld a) -> M a) -> Pos -> M a
readS m (x, y) = m $ \yv -> do
	xv <- V.read yv y
	V.read xv x

