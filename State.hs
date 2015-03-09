module State where

import Types

-- Adds a message to display.
addMessage :: String -> M ()
addMessage msg = do
	-- s <- get
	-- put $ s { messages = msg : messages s }
	return ()
