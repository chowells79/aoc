#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers >= 0.8.1
-}

import Data.List (unwords)

import Data.Map (Map)
import qualified Data.Map.Strict as M

import Data.Set (Set)
import qualified Data.Set as S

input :: Int -> IO String
input n = readFile name
  where
    name | n == 0 = "input/04.txt"
         | otherwise = "example/04-" ++ show n ++ ".txt"

type Barcodes = [Map Char (Set Int)]

parse1 :: String -> Barcodes
parse1 s = map l $ lines s
  where
    l = foldl' update M.empty . zip [0..]
    update m (i, c)
        | c == '?' = m
        | otherwise = M.upsert (maybe (S.singleton i) (S.insert i)) c m


solve :: Barcodes -> Int
solve = sum . map cost
  where
    cost m = head [ n
                  | n <- [1..]
                  , allDisjoint S.empty . M.elems $ fmap (S.map (`mod` n)) m
                  ]
    allDisjoint _ [] = True
    allDisjoint r (t:ts) = S.disjoint r t && allDisjoint (S.union r t) ts


parse2 :: String -> Barcodes
parse2 = parse1 . concat . lines

main :: IO ()
main = do
    inp <- input 0
    print . solve . parse1 $ inp
    print . solve . parse2 $ inp
