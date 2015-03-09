{-# LANGUAGE RankNTypes #-}

module World where

import Control.Monad.ST
import Control.Monad.State.Strict
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV
import Control.Applicative
import Data.Default

import Types
import Level

-- Creates a new game world from the specified level content.
makeWorld :: Level -> ST RealWorld S
makeWorld ls = execStateT go =<< S
	<$> thaw2 frontv
	<*> thaw2 backv
	<*> pure def
	<*> pure False
  where
	(frontv, backv) = levelVectors ls
	thaw2 = V.thaw <=< V.mapM V.thaw
	go = do
		return ()
		-- todo place player at a reasonable starting spot

worldWidth :: M Int
worldWidth = withWorld $ \w ->
	MV.length <$> MV.read w 0

worldHeight :: M Int
worldHeight = withWorld (return . MV.length)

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
	xv <- MV.read yv y
	MV.write xv x v

readS :: forall a. ((Vec2 a -> ST RealWorld a) -> M a) -> Pos -> M a
readS m (x, y) = m $ \yv -> do
	xv <- MV.read yv y
	MV.read xv x
