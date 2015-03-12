module Player.Consume where

import Control.Monad.State.Strict
import Data.Char

import Types
import Status
import Unicode
import World
import Spell
import Rand

isEdible :: Char -> Bool
isEdible c = isPunctuation c || isSymbol c || isLetter c

playerConsume :: Char -> M ()
playerConsume c = do
	p' <- playerConsume' c =<< gets player
	modify $ \w -> w { player = p' }

playerConsume' :: Char -> Player -> M Player
playerConsume' '!' p = do
	writeWorld (playerHead p) ' '
	showMessage "Yum! You grow longer.."
	return $ p { playerLen = succ (playerLen p) }
playerConsume' '.' p = do
	writeWorld (playerHead p) ' '
	roll <- randFrom [1..10 :: Int]
	if roll > 7
		then teachRandomSpell p
		else do
			showMessage "You try to remember a spell, but fail. (i:Inventory)"
			return p
playerConsume' c p | isPunctuation c || isSymbol c = return p
playerConsume' c p | isEdible c = do
	unless (spellCaster p) $
		showMessage $ "Swallowed " ++ unicodeCharDesc c
	return $ p { playerSwallowing = if isEdible c then Just c else Nothing }
playerConsume' _ p = return $ p { playerSwallowing = Nothing }
