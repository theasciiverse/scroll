module Curses where

import UI.NCurses
import Control.Monad.State.Strict
import qualified Data.Vector as V
import Data.Vector ((!))

import Types
import View

inCurses :: Curses a -> IO a
inCurses a = runCurses $ do
	setEcho False
	a

displayView :: View -> Curses Event
displayView view = loop (viewVisible view) 0 0
  where
	loop yv xdelta ydelta = do
		w <- defaultWindow
		(ymaxI, xmaxI) <- screenSize
		let ymax = fromIntegral ymaxI
		let xmax = fromIntegral (xmaxI -1)

		let (ytrimmer, yoff) = viewPort ydelta ymax (V.length yv)
		let yvtrimmed = ytrimmer yv

		let xsample = V.head yv
		let (xtrimmer, xoff) = viewPort xdelta xmax (V.length xsample)
		let xoffI = fromIntegral xoff

		updateWindow w $ do
			let clearline = drawLineH (Just (Glyph ' ' [])) xmaxI
			forM_ [0..ymax-2] $ \y -> do
				let yI = fromIntegral y
				let y' = y - yoff
				moveCursor yI 0
				void clearline
				when (y' < V.length yvtrimmed && y' >= 0) $ do
					let cs = V.toList $ xtrimmer $
						yvtrimmed ! y'
					unless (null cs) $ do
						moveCursor yI xoffI
						drawString cs

			let (headx, heady) = playerHeadPos (viewPlayer view)
			moveCursor (fromIntegral heady) (fromIntegral headx)
			putGlyph headGlyph		
		render

		let again = loop yv xdelta ydelta
		mev <- getEvent w Nothing
		case mev of
			Just (EventMouse _ _) -> again
			Just (EventUnknown _) -> again
			Just EventResized -> again
			Just ev -> return ev
			_ -> again

		{-
		case ev of
			Just (EventSpecialKey KeyLeftArrow) -> loop yv (xdelta+1) ydelta
			Just (EventSpecialKey KeyRightArrow) -> loop yv (xdelta-1) ydelta
			Just (EventSpecialKey KeyUpArrow) -> loop yv xdelta (ydelta+1)
			Just (EventSpecialKey KeyDownArrow) -> loop yv xdelta (ydelta-1)
			_ -> loop yv xdelta ydelta
		-}

putGlyph :: Glyph -> Update ()
putGlyph g = drawLineH (Just g) 1

headGlyph :: Glyph
headGlyph = Glyph '@' [AttributeStandout]
