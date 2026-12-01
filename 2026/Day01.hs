#!/usr/bin/env cabal
{- cabal:
build-depends: base
-}
import Data.List
import Control.Arrow ((&&&))

input :: Int -> IO String
input n = readFile name
  where
    name | n == 0 = "input/01.txt"
         | otherwise = "example/01-" ++ show n ++ ".txt"

parse :: String -> [Integer]
parse = map read . words

solve :: Int -> [Integer] -> Integer
solve problem =
    product .
    map snd .
    take 3 .
    (if problem == 1 then reverse else id) .
    sort .
    map (length &&& head) .
    group .
    sort


main :: IO ()
main = do
    inp <- parse <$> input 0
    print $ solve 1 inp
    print $ solve 2 inp
