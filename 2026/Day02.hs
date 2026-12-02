#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers
-}

{-# Language BangPatterns #-}

import Data.Map (Map)
import qualified Data.Map.Strict as M

import Data.Maybe

input :: Int -> IO String
input n = readFile name
  where
    name | n == 0 = "input/02.txt"
         | otherwise = "example/02-" ++ show n ++ ".txt"

waypoints :: String
waypoints = "roygbv"

dists :: Map Char [(Char, Int)]
dists = M.fromList . take l . rotato $ waypoints
  where
    l = length waypoints
    rotato (w:ws) =
        (w, zip (w : reverse ws) [l, l - 1 ..]) : rotato (ws ++ [w])


solve1 :: String -> Int
solve1 program = sum $ zipWith cost ('r':program) program
  where
    cost q r = fromJust . lookup r $ dists M.! q


solve2 :: String -> Int
solve2 program = sum $ go 'r' initialCounts
  where
    initialCounts = M.fromListWith (+) . zip program . repeat $ 1

    go current counts = foldr continue [] available
      where
        continue (next, cost, counts') _ = cost : go next counts'
        ranked = dists M.! current
        available = [ (r, k, c)
                    | (r, k) <- ranked
                    , M.findWithDefault 0 r counts > 0
                    , let c = M.adjust (subtract 1) r counts
                    ]

main :: IO ()
main = do
    inp <- head . words <$> input 0
    print $ solve1 inp
    print $ solve2 inp
