module CharMap where

import qualified Data.Map as M

import Types

data CharUse
	= Movement Direction
	| Inventory
	| Help
	| Quit
	| Wait

charMap :: M.Map Char CharUse
charMap = M.fromList
	[ ('h', Movement DLeft)
	, ('j', Movement DDown)
	, ('k', Movement DUp)
	, ('l', Movement DRight)
	, ('d', Movement DDive)

	, ('i', Inventory)
	, ('?', Help)
	, ('Q', Quit)
	, ('.', Wait)

	]
