module Main (main) where

import Lib

pipeline :: Logger Int
pipeline = do 
	a <- logSquare 54
	b <- logIncrement a
	c <- logNull b
	return c

main :: IO ()
main = print $ runLogger $ pipeline
