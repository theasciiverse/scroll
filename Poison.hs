module Poison where

import Control.Monad.State.Strict
import qualified Data.CaseInsensitive as CI
import qualified Data.Map as M
import Control.Applicative

import Types
import Rand
import Status
import Time
import Peruser
import Poison.Enum
import CharMap

type PoisonEffect = M NextStep -> M NextStep

poisons :: M.Map (CI.CI Char) PoisonEffect
poisons = M.fromList
	[ (find PoisonMold, mold)
	]
  where
	find p = case M.lookup (Poison p) charUseMap of
		Nothing -> error $ "internal error; cannot find " ++ show p ++ " in charUseMap"
		Just c -> CI.mk c

mold :: PoisonEffect
mold cont = do
	showMessage "You ate the Mold. You feel lethargic.."
	origspeed <- peruseSpeed <$> gets peruser
	let newspeed = max 0 (origspeed - 2)
	let delta = origspeed - newspeed
	changePeruser $ \p -> p
		{ peruseSpeed = newspeed
		, peruseCountDown = peruseCountDown p - 1
		}
	duration <- randM $ randomR (10,15)
	fork (slowdown delta duration) cont
  where
	slowdown :: Int -> Int -> M NextStep
	slowdown delta 0 = do
		-- Note use of delta to restore, not origspeed.
		-- Other things may also be changing the peruser speed.
		changePeruser $ \p -> p { peruseSpeed = peruseSpeed p + delta }
		showMessage "You feel less lethargic now."
		endThread
	slowdown delta n = next $ \_ -> slowdown delta (n-1)
