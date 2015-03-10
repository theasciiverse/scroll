module Spell where

import qualified Data.Set as S
import qualified Data.CaseInsensitive as CI

import Types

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
spell name ingredients hint = Spell name (hint ("«" ++ ingredients ++ "»")) $
	S.fromList $ map CI.mk ingredients

obliterate :: Spell
obliterate = spell "Obliterate" "o" (++ ", how to digest these letters?") $ do
	return ()

new :: Spell
new = spell "New" "new" (++ "is a way to change what magic letters do") $ do
	return ()

whiteOut :: Spell
whiteOut = spell "Whiteout" "w" (++ " will clear the way") $ do
	return ()

genocide :: Spell
genocide = spell "Genocide Letter" "gen" (\i -> "Use " ++ i ++ " with care, it wipes the scroll bare!" ) $ do
	return ()


