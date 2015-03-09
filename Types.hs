module Types where

import Control.Monad.ST
import Control.Monad.State.Strict
import Data.Vector.Mutable (MVector)
import Data.Vector (Vector)
import Data.Default
import Data.Tuple
import UI.NCurses (Event)

-- Most code that updates the world runs in this monad stack.
type M = StateT S (ST RealWorld)

-- User input.
type Input = Char

-- Game state.
data S = S
	{ world :: World
	, flipSide :: World
	, player :: Player
	, scrollHasFlipped :: Bool
	, buffer :: (Vec2 Char, Vec2 Char)
	}

flipOver :: S -> S
flipOver s = s
	{ world = flipSide s
	, flipSide = world s
	-- TODO: need to reposition player
	, scrollHasFlipped = True
	, buffer = swap (buffer s)
	}

type Vec2 a = MVector RealWorld (MVector RealWorld a)
type World = Vec2 Char

-- View of the game to display.
data View = View
	{ viewVisible :: Vector (Vector Char)
	, viewPlayer :: Player
	}

type Pos = (Int, Int) -- x, y (from upper left corner)

data Player = Player
	{ playerHeadPos :: Pos
	, playerBodyPos :: [Pos]
	, playerLen :: Int -- ^ including head
	}

instance Default Player where
	def = Player
		{ playerHeadPos = (6,6)
		, playerBodyPos = []
		, playerLen = 3
		}

-- Calculates a new state of the world based on the provided Input.
-- Returns new View, and a continuation to handle the next step.
type Step = Event -> M NextStep
data NextStep = NextStep View (Maybe Step)

type Level = [String]
