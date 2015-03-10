{-# LANGUAGE RankNTypes #-}

module World where

import Control.Monad.ST
import Control.Monad.State.Strict
import qualified Data.Vector as V
import Data.Vector ((!))
import qualified Data.Vector.Mutable as MV
import Control.Applicative
import Data.Default

import Types
import Level
import Level.Border
import Player
import Spell

-- Creates a new game world from the specified level content.
makeWorld :: Level -> Integer -> Rand -> ST RealWorld S
makeWorld ls screenheight r = do
	(front, frontbuf) <- setup frontv
	(back, backbuf) <- setup backv
	addCap front
	addCap back
	let s = S
		{ world = front
		, flipSide = back
		, player = def { playerSpells = startingSpells }
		, bottomBuffer = (frontbuf, backbuf)
		, topBuffer = 0
		, peruser = def
		, randSource = r
		, helpShown = False
		, messages = []
		, spells = allSpells
		}
	execStateT startingPosition s
  where
	(frontv, backv) = levelVectors ls

	-- 2 for each end of scroll
	scrollsize = fromIntegral $ screenheight - 4

	setup :: V.Vector (V.Vector Char) -> ST RealWorld (World, Vec2 Char)
	setup v = do
		mv <- V.mapM V.thaw v
		let (w, b) = V.splitAt (scrollsize - 1) mv
		-- grow for scroll cap
		let p = V.singleton (w ! 0)
		let w' = V.concat [p,p,w,p,p]
		(,)
			<$> V.thaw w'
			<*> V.thaw b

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
