module Types where

import Control.Monad.ST
import Control.Monad.State.Strict
import Data.Vector.Mutable
import Data.Vector
import Data.Default
import qualified Data.Set as S

-- Most code that updates the world runs in this monad stack.
type M = StateT S (ST RealWorld)

-- User input.
type Input = Char

-- Game state.
data S = S
	{ world :: World
	, actors :: Actors
	, messages :: [String]
	, player :: Player
	, monsters :: S.Set Monster
	}

type Vec2 a = MVector RealWorld (MVector RealWorld a)
type World = Vec2 Char
type Actors = Vec2 Actor

-- View of the game to display.
data View = View
	{ viewVisible :: Vector (Vector Char)
	, viewMessages :: [String]
	, viewStatusLine :: String
	}

type Pos = (Int, Int) -- x, y (from upper left corner)

data Actor
	= Empty
	| Head
	| Tail
	| AMonster Monster
	deriving (Show, Eq)

data Player = Player
	{ playerHeadPos :: Pos
	, playerBodyPos :: [Pos]
	, playerLen :: Int -- ^ including head
	}

instance Default Player where
	def = Player
		{ playerHeadPos = (0,0)
		, playerBodyPos = []
		, playerLen = 3
		}

data Monster
	= Bug Pos
	| Mold Pos
	deriving (Show, Eq, Ord)

-- Calculates a new state of the world based on the provided Input.
-- Returns new View, and a continuation to handle the next step.
type Step = Input -> M NextStep
data NextStep = NextStep View (Maybe Step)
