module Input where

import System.IO

import Types

prepInput :: IO ()
prepInput = hSetBuffering stdin NoBuffering

getInput :: IO Input
getInput = getChar
