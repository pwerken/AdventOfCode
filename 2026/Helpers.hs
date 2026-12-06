module Helpers where

import Data.List (group, sortBy)

solve :: Show a => String -> (String -> a) -> IO ()
solve nr solver = let filename = "input-day" ++ nr ++ ".txt"
                   in readFile filename >>= putStrLn . show . solver

mapFst :: (a -> b) -> (a, c) -> (b, c)
mapFst = (flip mapTuple) id

mapSnd :: (a -> b) -> (c, a) -> (c, b)
mapSnd = mapTuple id

mapTuple :: (a -> c) -> (b -> d) -> (a, b) -> (c, d)
mapTuple f g (x, y) = (f x, g y)

split :: Eq a => a -> [a] -> ([a], [a])
split x = mapSnd (drop 1) . span (/= x)

splitOn :: Eq a => a -> [a] -> [[a]]
splitOn _ [] = []
splitOn x xs = first : splitOn x rest
  where
    (first, rest) = split x xs

sortWith :: Ord b => (a -> b) -> [a] -> [a]
sortWith f = sortBy (\a b -> compare (f a) (f b))
