module Spell where

import Control.Monad.State.Strict
import qualified Data.Set as S
import qualified Data.CaseInsensitive as CI
import Data.Char
import Data.Maybe

import Types
import Player
import World
import Status

-- All spells in the game. Note though that the spells active in the world
-- can change at run time; it's in the state.
allSpells :: S.Set Spell
allSpells = S.fromList
	[ whiteOut
	] `S.union` startingSpells

-- All spells that the player starts off knowning.
startingSpells :: S.Set Spell
startingSpells = S.fromList
	[ obliterate
	, new
	]

spell :: String -> String -> (String -> String) -> M () -> Spell
spell name ingredients hint = Spell name 
	(hint ("«" ++ map toUpper ingredients ++ "»"))
	(S.fromList $ map CI.mk ingredients)

obliterate :: Spell
obliterate = spell "Vomit" "v" (++ " helps when you've swallowed too many letters?") $ do
	showMessage $ "You cast a spell to clear your stomach."
	p <- gets player
	let l = catMaybes $ playerSwallowing p : (map segmentSwallowed (playerBody p))
	removeIngredients (S.fromList $ map CI.mk l)
	modifyPlayer $ \pl -> pl { playerSwallowing = Nothing }

new :: Spell
new = spell "New" "new" (++ "is a way to change what magic letters do") $ do
	return ()

whiteOut :: Spell
whiteOut = spell "Whiteout" "w" (++ " will clear the way") $ do
	return ()

genocide :: Spell
genocide = spell "Genocide Letter" "gen" (\i -> "Use " ++ i ++ " with care, it wipes the scroll bare!" ) $ do
	return ()

data ToggleInvokeResult
	= InvokedChar
	| DeInvokedChar
	| NoInvoke

toggleInvoke :: Char -> Player -> (ToggleInvokeResult, Player)
toggleInvoke c p = case break matching (playerBody p) of
	(_, []) -> (NoInvoke, p)
	(presegs, s : postsegs) ->
		let invoked = not (segmentInvoked s)
		    s' = s { segmentInvoked = invoked }
		    p' = p { playerBody = presegs ++ [s'] ++ postsegs }
		    result = if invoked then InvokedChar else DeInvokedChar
		in (result, p')
  where
	ci = CI.mk c
	matching s = case segmentSwallowed s of
		Just sc | CI.mk sc == ci -> True
		_ -> False

-- It's possible for multiple spells to use the same ingredients. In this
-- case, all matching spells are returned.
checkInvokedSpells :: Player -> [Spell]
checkInvokedSpells p = S.toList matches
  where
	invokedingredients = S.fromList $ map CI.mk $ catMaybes $
		map avail $ playerBody p
	avail s
		| segmentInvoked s = segmentSwallowed s
		| otherwise = Nothing
	match sp = all (`S.member` invokedingredients) $ S.toList $ spellIngredients sp
	matches = S.filter match (playerSpells p)

removeIngredients :: S.Set (CI.CI Char) -> M ()
removeIngredients is = do
	segs <- mapM go . playerBody =<< gets player
	modifyPlayer $ \p -> p { playerBody = segs }
  where
	go seg = case segmentSwallowed seg of
		Just c | S.member (CI.mk c) is -> do
			writeWorld (getPos seg) ' '
			return $ seg
				{ segmentSwallowed = Nothing
				, segmentInvoked = False
				}
		_ -> return seg

invoke :: [Spell] -> M ()
invoke l = do
	mapM_ spellAction l
	removeIngredients $ S.unions $ map spellIngredients l
