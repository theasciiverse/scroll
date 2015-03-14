module Curses where

import UI.NCurses hiding (Window)
import Control.Monad.State.Strict
import qualified Data.Vector as V
import Data.Vector ((!))
import Control.Applicative

import Types
import View

inCurses :: (Palette -> Curses a) -> IO a
inCurses a = runCurses $ do
	void $ setCursorMode CursorInvisible
	setEcho False
	palette <- assignColors
	a palette

data Palette = Palette
	{ swallowedColor :: ColorID
	, invokedColor :: ColorID
	}

assignColors :: Curses Palette
assignColors = Palette
	<$> newColorID ColorYellow ColorBlack 1
	<*> newColorID ColorGreen ColorBlack 2

paint :: Palette -> (Palette -> ColorID) -> Update a -> Update a
paint palette selectcolor a = do
	setColor (selectcolor palette)
	r <- a
	setColor defaultColorID
	return r

putGlyph :: Glyph -> Update ()
putGlyph g = drawLineH (Just g) 1

headGlyph :: Glyph
headGlyph = bodyGlyph '@'

bodyGlyph :: Char -> Glyph
bodyGlyph c = Glyph c [AttributeStandout]

swallowedGlyph :: Char -> Glyph
swallowedGlyph c = Glyph c [AttributeStandout]

stomachColor :: Segment -> (Palette -> ColorID)
stomachColor s
	| segmentInvoked s = invokedColor
	| otherwise = swallowedColor

cursorTo :: Pos -> Update ()
cursorTo (x, y) = moveCursor (fromIntegral y) (fromIntegral x)

drawPlayer :: Palette -> Player -> Update ()
drawPlayer palette p = do
	-- draw the body from the last segment to first, since
	-- segments sometimes sit on top of other segments.
	forM_ (reverse (playerBody p)) $
		drawSegment palette

	-- draw head last so the cursor is over it
	cursorTo (playerHead p)
	putGlyph headGlyph

drawSegment :: Palette -> Segment -> Update ()
drawSegment palette s
	| segmentSide s == CurrentSide = do
		cursorTo (segmentPos s)
		case segmentSwallowed s of
			Nothing -> putGlyph $ bodyGlyph $
				bodyChar $ segmentDirection s
			Just c -> paint palette (stomachColor s) $
				putGlyph $ swallowedGlyph c
	| otherwise = return ()

drawWindow :: Integer -> Int -> Window -> Update ()
drawWindow ymax xmax (Window (x,y) l) =
	when (x < xmax) $ do
		let xI = fromIntegral x
		let yI = fromIntegral y
		forM_ [0..length l - 1] $ \n -> do
			let yp = yI+fromIntegral n
			when (yp < ymax) $ do
				moveCursor yp xI
				drawString (l !! n)

displayView :: View -> Palette -> Maybe Integer -> Curses (Maybe Event)
displayView view palette timeoutms = loop (viewVisible view) 0 0
  where
	loop yv xdelta ydelta = do
		w <- defaultWindow
		(ymaxI, xmaxI) <- screenSize
		let ymax = fromIntegral ymaxI
		let xmax = fromIntegral xmaxI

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

			drawPlayer palette (viewPlayer view)
			mapM_ (drawWindow ymaxI xmax) (viewWindows view)
		render

		let again = loop yv xdelta ydelta
		mev <- getEvent w timeoutms
		case mev of
			Just (EventMouse _ _) -> again
			Just (EventUnknown _) -> again
			Just EventResized -> again
			Just ev -> return (Just ev)
			Nothing -> return Nothing
