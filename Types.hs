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

data Side = CurrentSide | FlipSide | InSide
	deriving (Eq)

type Vec2 a = MVector RealWorld (MVector RealWorld a)
type World = Vec2 Char

-- View of the game to display.
data View = View
	{ viewVisible :: Vector (Vector Char)
	, viewPlayer :: Player
	}

type Pos = (Int, Int) -- x, y (from upper left corner)

class Positioned a where
	getPos :: a -> Pos

data Player = Player
	{ playerHead :: Pos
	, playerBody :: [Segment] -- ^ first segment is next to head
	, playerLen :: Int -- ^ including head
	}

data Segment = Segment Pos Char Side

instance Default Player where
	def = Player
		{ playerHead = (0,0)
		, playerBody = []
		, playerLen = 5
		}

instance Positioned Player where
	getPos = playerHead

instance Positioned Segment where
	getPos (Segment p _ _) = p

-- Calculates a new state of the world based on the provided Input.
-- Returns new View, and a continuation to handle the next step.
type Step = Event -> M NextStep
data NextStep = NextStep View (Maybe Step)

type Level = [String]

class Flippable a where
	flipOver :: a -> a

instance Flippable Side where
	flipOver CurrentSide = FlipSide
	flipOver FlipSide = CurrentSide
	flipOver InSide = InSide

instance Flippable S where
	flipOver s = s
		{ world = flipSide s
		, flipSide = world s
		, player = flipOver (player s)
		, scrollHasFlipped = True
		, buffer = swap (buffer s)
		}

instance Flippable Player where
	flipOver p = p { playerBody = map flipOver (playerBody p) }

instance Flippable Segment where
	flipOver (Segment p c s) = Segment p c (flipOver s)
