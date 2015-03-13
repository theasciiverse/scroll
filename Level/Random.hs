module Level.Random where

import System.Random
import Data.Char

import Types
import Rand

type Word = String
type Stream = [Word]

targetwidth :: Int
targetwidth = 70

-- formatLevel :: forall a. ([a] -> [a]) -> Int -> Stream -> Level
formatLevel f = go 0 [] [] 
  where
	go :: Int -> [String] -> [String] -> Int -> Stream -> [String]
	go _ currline ls _ [] = f (unwords currline:ls)
	go _ currline ls 0 _ = f (unwords currline:ls)
	go currwidth currline ls n (w:ws)
		| w == "\n" = go 0 [] (unwords currline:ls) (n-1) ws
		| newwidth > targetwidth = go 0 [] (unwords currline:ls) (n-1) (w:ws)
		| otherwise = go newwidth (w:currline) ls n ws
		where
			newwidth = currwidth + length w + 1

data Feature
	= NoFeature
	| ElipsesFeature
	| EOLFeature
	| NewParaFeature Int
	| CorridorFeature Int
	deriving (Ord, Eq)

instance Random Feature where
	randomR _ g = random g
	random = go . randomR (1,100 :: Int)
	  where
		go (n, g)
			| n < 5 = (ElipsesFeature, g)
			| n < 8 = 
				let (l, g') = randomR (2,4) g
				in (NewParaFeature l, g')
			| n < 10 = (EOLFeature, g)
			| n < 12 =
				let (l, g') = randomR (10, targetwidth `div` 3) g
				in (CorridorFeature l, g')
			| otherwise = (NoFeature, g)

featureStream :: Rand -> [Feature]
featureStream r = withStdGen r (repeat NoFeature) randoms

addFeatures :: [(Word, Feature)] -> Stream
addFeatures [] = []
addFeatures ((w, f):rest) = case f of
	NoFeature -> w : addFeatures rest
	ElipsesFeature -> ".." : cont
	NewParaFeature n -> ('\n' : replicate n ' ') : cont
	EOLFeature -> "\n" : cont
	CorridorFeature n -> replicate n ' ' : cont
  where
	cont = addFeatures ((w, NoFeature):rest)
