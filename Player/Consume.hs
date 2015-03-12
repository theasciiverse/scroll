module Player.Consume where

import Control.Monad.State.Strict
import Data.Char
import qualified Data.CaseInsensitive as CI

import Types
import Status
import Unicode
import World
import Spell
import Rand
import Player

isEdible :: Char -> Bool
isEdible c = isPunctuation c || isSymbol c || isLetter c

playerConsume :: M NextStep -> Char -> M NextStep
playerConsume cont = handle
  where
	handle '!' = do
		immediateConsume
		showMessage "Yum! You grow longer.."
		modifyPlayer $ \p -> p { playerLen = succ (playerLen p) }
		cont
	handle '.' = do
		immediateConsume
		roll <- randFrom [1..10 :: Int]
		if roll > 7
			then do
				p' <- teachRandomSpell =<< gets player
				modifyPlayer $ \_ -> p'
			else showMessage "You try to remember a spell, but fail. (i:Inventory)"
		cont
	handle c | isPunctuation c || isSymbol c = cont
	handle c | isEdible c = do
		let ci = CI.mk c
		if isMonster ci
			then do
				modifyPlayer $ \p -> p { playerSwallowing = Nothing }
				ateMonster ci cont
			else swallowIngredient c cont
	handle _ = do
		modifyPlayer $ \p -> p { playerSwallowing = Nothing }
		cont

immediateConsume :: M ()
immediateConsume = do
	p <- gets player
	writeWorld (playerHead p) ' '

swallowIngredient :: Char -> M NextStep -> M NextStep
swallowIngredient c cont = do
	p <- gets player
	unless (spellCaster p) $
		showMessage $ "Swallowed " ++ unicodeCharDesc c
	modifyPlayer $ \_ -> p { playerSwallowing = Just c }
	cont

oMonster :: CI.CI Char
oMonster = CI.mk 'o'

isMonster :: CI.CI Char -> Bool
isMonster c | c == oMonster = True
isMonster _ = False

ateMonster :: CI.CI Char -> M NextStep -> M NextStep
ateMonster c cont | c == oMonster = do
	cont
ateMonster _ cont = cont
