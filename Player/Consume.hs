module Player.Consume where

import Control.Monad.State.Strict
import Data.Char

import Types
import Status
import Unicode
import World

isEdible :: Char -> Bool
isEdible c = isPunctuation c || isSymbol c || isLetter c

playerConsume :: Char -> M ()
playerConsume c
	| c == '!' = do
		p <- gets player
		modify $ \w -> w { player = p { playerLen = succ (playerLen p) } }
		writeWorld (playerHead p) ' '
		showMessage "Yum! You grow longer.."
	| isEdible c = do
		p <- gets player
		modify $ \w -> w { player = p { playerSwallowing = if isEdible c then Just c else Nothing } }
		unless (spellCaster p) $
			showMessage $ "Swallowed " ++ unicodeCharDesc c
	| otherwise = return ()
