module State where

import Control.Monad.State.Strict

import Types

-- Adds a message to display.
addMessage :: String -> M ()
addMessage msg = do
	s <- get
	put $ s { messages = msg : messages s }
