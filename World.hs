{-# LANGUAGE RankNTypes #-}

module World where

import Control.Monad.ST
import Control.Monad.State.Strict
import qualified Data.Vector.Mutable as V
import Control.Applicative
import qualified Data.Set as S
import Data.Default

import Types

-- Creates a new game world, using the String as its basis.
makeWorld :: String -> ST RealWorld S
makeWorld str = execStateT go =<< S
	<$> V.new nlines
	<*> V.new nlines
	<*> pure []
	<*> pure def
	<*> pure S.empty
  where
	ncolumns = 100
	nlines = 100 -- todo: base on str
	go = withS $ \s -> 
		forM_ [0..nlines-1] $ \y -> do
			wxv <- V.new ncolumns
			V.set wxv ' '
			-- todo use str
			forM_ [0..100-1] $ \n ->
				V.write wxv n (head $ show n)
			V.write (world s) y wxv

			axv <- V.new ncolumns
			V.set axv Empty
			V.write (actors s) y axv
			-- todo place player at a reasonable starting spot

-- Writes a Char to a position in the world.
writeWorld :: Pos -> Char -> M ()
writeWorld = writeS withWorld

-- Reads a Char from a position in the world.
readWorld :: Pos -> M Char
readWorld = readS withWorld

writeActor :: Pos -> Actor -> M ()
writeActor = writeS withActors

readActor :: Pos -> M Actor
readActor = readS withActors

withWorld :: (World -> ST RealWorld a) -> M a
withWorld = withS . (. world)

withActors :: (Actors -> ST RealWorld a) -> M a
withActors = withS . (. actors)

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
	
