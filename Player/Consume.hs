module Player.Consume where

import Control.Monad.State.Strict
import Data.Char
import qualified Data.CaseInsensitive as CI
import qualified Data.Map as M

import Types
import Status
import Unicode
import World
import Spell
import Rand
import Player
import Poison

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
	handle c | isEdible c = case M.lookup (CI.mk c) poisons of
		Just poison -> do
			immediateConsume
			modifyPlayer $ \p -> p { playerSwallowing = Nothing }
			poison cont
		Nothing -> do
			swallowIngredient c cont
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
