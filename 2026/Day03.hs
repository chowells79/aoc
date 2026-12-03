#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers
-}

import Data.Map (Map)
import qualified Data.Map as M

import Data.Set (Set)
import qualified Data.Set as S

import Data.List (elemIndices, tails)
import Data.Maybe (fromMaybe)

input :: Int -> IO String
input n = readFile name
  where
    name | n == 0 = "input/03.txt"
         | otherwise = "example/03-" ++ show n ++ ".txt"

type Grid = Map Int (Set Int)

parse :: String -> Grid
parse s = M.fromList [ (r, S.fromList $ elemIndices '#' l)
                     | (r, l) <- zip [0..] (lines s)
                     ]

(!) :: Grid -> (Int, Int) -> Bool
g ! (r, c) = case g M.!? r of
    Nothing -> False
    Just l -> S.member c l


solve1 :: Grid -> Int
solve1 g = sum
    [ 1
    | (r1, cs) <- M.toList g
    , (c1 : ctail) <- tails $ S.toList cs
    , c2 <- ctail
    , let { r2 = r1 + c2 - c1 }
    , g ! (r2, c1)
    , g ! (r2, c2)
    ]


toList :: Grid -> [(Int, Int)]
toList g = [ (r, c) | (r, cs) <- M.toList g, c <- S.toList cs ]


solve2 :: Grid -> Int
solve2 g = sum
    [ 1
    | ((r1, c1) : t) <- tails $ toList g
    , (r2, c2) <- t
    , r2 > r1
    , c2 >= c1
    , let { dr = r2 - r1 ; dc = c2 - c1 }
    , g ! (r1 - dc, c1 + dr)
    , g ! (r2 - dc, c2 + dr)
    ]


main :: IO ()
main = do
    inp <- parse <$> input 0
    print $ solve1 inp
    print $ solve2 inp
