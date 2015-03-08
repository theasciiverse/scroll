module Curses where

import UI.NCurses
import Control.Monad.State.Strict
import qualified Data.Vector as V

import Types
import View

inCurses :: Curses a -> IO a
inCurses a = runCurses $ do
	setEcho False
	a

displayView :: View -> Curses ()
displayView view = loop (viewVisible view) 0 0
  where
	loop yv xdelta ydelta = do
		w <- defaultWindow
		(ymaxI, xmaxI) <- screenSize
		let ymax = fromIntegral ymaxI
		let xmax = fromIntegral (xmaxI -1)

		let (ytrimmer, yoff) = viewPort ydelta ymax (V.length yv)
		let xv = V.head yv
		let (xtrimmer, xoff) = viewPort xdelta xmax (V.length xv)
		-- TODO: move up and down, and display all vectors, not
		-- just one.

		updateWindow w $ do
			let clearline = drawLineH (Just (Glyph ' ' [])) xmaxI
			forM_ [0..ymaxI-2] $ \y -> do
				moveCursor y 0
				void clearline
				let cs = V.toList $ xtrimmer xv
				unless (null cs) $ do
					moveCursor y (fromIntegral xoff)
					drawString cs

			moveCursor (ymaxI-1) 0
			clearline
			drawString $ viewStatusLine view ++ " " ++ show (ydelta, xdelta, xoff, xmax)
		render
		ev <- getEvent w Nothing
		case ev of
			Just (EventSpecialKey KeyLeftArrow) -> loop yv (xdelta+1) ydelta
			Just (EventSpecialKey KeyRightArrow) -> loop yv (xdelta-1) ydelta
			Just (EventSpecialKey KeyUpArrow) -> loop yv xdelta (ydelta+1)
			Just (EventSpecialKey KeyDownArrow) -> loop yv xdelta (ydelta-1)
			_ -> loop yv xdelta ydelta
