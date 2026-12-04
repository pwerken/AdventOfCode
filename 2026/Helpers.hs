module Helpers where

import Data.List (group, sortBy)

solve :: Show a => String -> (String -> a) -> IO ()
solve nr solver = let filename = "input-day" ++ nr ++ ".txt"
                   in readFile filename >>= putStrLn . show . solver

sortWith :: Ord b => (a -> b) -> [a] -> [a]
sortWith f = sortBy (\a b -> compare (f a) (f b))
