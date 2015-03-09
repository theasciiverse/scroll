module Curses where

import UI.NCurses
import Control.Monad.State.Strict
import qualified Data.Vector as V
import Data.Vector ((!))

import Types
import View

inCurses :: Curses a -> IO a
inCurses a = runCurses $ do
	-- perversely, this makes the cursor be displayed,
	-- which is what we want, as it's over the head of the worm
	void $ setCursorMode CursorInvisible
	setEcho False
	a

putGlyph :: Glyph -> Update ()
putGlyph g = drawLineH (Just g) 1

headGlyph :: Glyph
headGlyph = Glyph '@' [AttributeStandout]

bodyGlyph :: Char -> Glyph
bodyGlyph c = Glyph c [AttributeBold]

drawPlayer :: Player -> Update ()
drawPlayer p = do
	-- draw the body from the last segment to first, since
	-- segments sometimes sit on top of other segments.
	forM_ (reverse $ playerBody p)
		drawSegment

	-- draw head last so the cursor is over it
	let (x, y) = playerHead p
	moveCursor (fromIntegral y) (fromIntegral x)
	putGlyph headGlyph
  where
	
drawSegment :: Segment -> Update ()
drawSegment (Segment (x, y) c side)
	| side == CurrentSide = do
		moveCursor (fromIntegral y) (fromIntegral x)
		putGlyph (bodyGlyph c)
	| otherwise = return ()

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

			drawPlayer (viewPlayer view)
		render

		let again = loop yv xdelta ydelta
		mev <- getEvent w Nothing
		case mev of
			Just (EventMouse _ _) -> again
			Just (EventUnknown _) -> again
			Just EventResized -> again
			Just ev -> return ev
			_ -> again
