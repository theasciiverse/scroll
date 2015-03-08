module View where

import qualified Data.Vector as V
import Control.Applicative
import Control.Monad.ST

import Types

mkView :: S -> ST RealWorld (View, S)
mkView s = do
	view <- View
		<$> visible
		<*> pure (messages s)
		<*> pure (statusLine (player s))
		<*> pure (player s)
	-- messages are in the view, so remove from status
	let s' = s { messages = [] }
	return (view, s')
  where
	visible = do
		v <- V.mapM V.freeze =<< V.freeze (world s)
		-- TODO: add display of player and actors
		return v

statusLine :: Player -> String
statusLine p = unwords
	[ "Length:"
	, pad 4 $ show $ playerLen p
	, "Scroll depth:"
	, pad 4 $ show $ maximum $ map snd $ playerHeadPos p : playerBodyPos p
	]
  where
	pad n s = s ++ replicate (n - length s) ' '

{- Calculates a viewport into a vector that may be larger than the screen.
 - 
 - Given an delta to shift the viewport and the number of items that will
 - fit on the screen, and the length of the vectors being viewed,
 - returns a function to trim vectors to fit on the screen,
 - and the offset to use when displaying a trimmed vector.
 -}
viewPort :: Int -> Int -> Int -> (V.Vector a -> V.Vector a, Int)
viewPort delta num vlen
	| vis <= 0 = (const V.empty, 0)
	| delta < 0 = (V.slice (abs delta) vis, 0)
	| otherwise = (V.slice 0 vis, delta)
  where
	vis
		| delta < 0 = min num (vlen + delta)
		| num > vlen = if delta > num then 0 else vlen
		| otherwise = min (num - delta) (vlen - delta)
