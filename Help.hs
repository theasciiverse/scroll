module Help where

import Types
import Status

helpWindow :: M ()
helpWindow = showWindow (3,3) $ map (\l -> " " ++ l ++ " ")
	[ "Move: HJKL or arrow keys"
	, ""
	, "Navigate through the whitespace on your way down the scroll."
	, "Move over a letter to swallow it. (Punctuation is tasty too!)"
	, "You cannot move entirely past some swallowed letters."
	, "(Back up if you get stuck!)"
	, ""
	, "D: Dive to other side of scroll"
	, "I: Spell inventory"
	, "TAB: Force screen refresh"
	, ""
	, "To cast a spell, swallow the spell components,"
	, "and type the magic letter or phrase."
	, ""
	, "Scroll is a 7DRL 2015 entry!"
	, "GPL-2+ Copyright 2015 by Joey Hess <scroll@joeyh.name>"
	]
