module Lib
    ( logNull 
    , logIncrement 
    , logSquare 
    , runLogger
    , Logger(..)
    ) where

logSquare :: Int -> Logger Int
logSquare x = Logger ["Square of number " ++ show x] (x * x)

logIncrement :: Int -> Logger Int 
logIncrement x = Logger ["Increment +1"] (x+1)

logNull :: Int -> Logger Int
logNull x = Logger ["Nulling " ++ show x] (0)

data Logger a = Logger [String] a

runLogger :: Logger a -> ([String], a)
runLogger (Logger logs val) = (logs, val)

instance Functor Logger where
	fmap f (Logger logs x) = Logger logs (f x)

instance Applicative Logger where
	pure x = Logger [] x
	(Logger logs1 f) <*> (Logger logs2 x) = Logger (logs1 ++ logs2) (f x)

instance Monad Logger where
	(Logger logs1 x) >>= f = 
		let Logger logs2 y = f x
		in Logger (logs1 ++ logs2) y
