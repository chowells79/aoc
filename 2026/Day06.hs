#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers
-}

import Text.ParserCombinators.ReadP
import Data.Char (isDigit)

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M

import Data.Set (Set)
import qualified Data.Set as S

input :: Int -> IO ([(Int, (Int, Int))], Int, String)
input n = (,,) extra1 extra2 <$> readFile name
  where
    name
        | n == 0 = "input/06.txt"
        | otherwise = "example/06-" ++ show n ++ ".txt"
    extra1
        | n == 0 =    [ (1, (47, 30))
                      , (2, (29, 59))
                      , (3, (56, 35))
                      ]
        | otherwise = [ (1, (11, 20))
                      , (2, (10, 22))
                      , (3, (12, 20))
                      ]
    extra2
        | n == 0 = 2026
        | otherwise = 7

type Graph a = Map a (Set a)

parse :: String -> Graph Int
parse s = case readP_to_S full s of
            [(x, "")] -> x
            x -> error $ "Parse error: " ++ (show x)
  where
    full = graph <$> many1 line <* eof

    graph l = M.fromListWith (S.union) $ do
        (i, js) <- l
        j <- js
        [(i, S.singleton j), (j, S.singleton i)]

    line = (,) <$> num <* char '-' <*> sepBy num (char ',') <* skipSpaces
    num = read <$> munch1 isDigit

layout :: Ord a => Graph a -> [[a]]
layout g = top : rest
  where
    (g', top) = go (M.delete corner g) [corner]
      where
        corner = head [ i | (i, s) <- M.toList g, S.size s == 2 ]
        go avail stack@(prev : _)
            | S.size adj == 2 = (avail', stack')
            | otherwise = go avail' stack'
          where
            neighbors = M.toList $ M.restrictKeys avail (g M.! prev)
            (cur, adj) = head [ n | n@(_, s) <- neighbors, S.size s < 4 ]
            avail' = M.delete cur avail
            stack' = cur : stack
    rest = rows g' top
      where
        rows avail above
            | M.null avail = []
            | otherwise = row : rows avail' row
          where
            (avail', row) = go avail id above
            go a r [] = (a, r [])
            go a r (u:us) = go a' (r . (c :)) us
              where
                c = fst . M.findMin . M.restrictKeys a $ g M.! u
                a' = M.delete c a

middle :: [a] -> a
middle s = go s s
  where
    go (_:xs) (_:_:ys) = go xs ys
    go (x:_) _ = x


solve1 :: Ord a => Graph a -> a
solve1 = middle . middle . layout


solve2 :: Ord a => [(a, (Int, Int))] -> a -> Graph a -> (Int, Int)
solve2 coords target graph = final M.! target
  where
    final = head . filter valid . map displace $ possibilities

    possibilities = take 4 (iterate rotate l) ++ take 4 (iterate rotate r)
      where
        l = layout graph
        r = reverse l

        rotate (g1:g1s) = go (map pure g1) g1s
          where
            go acc [] = acc
            go acc (g:gs) = go (zipWith (:) g acc) gs

    valid locs = and [ locs M.! i == (x, y) | (i, (x, y)) <- coords ]

    displace grid = fmap (\(x, y) -> (x + dx, y + dy)) locs
      where
        (locI, (locX, locY)) = head coords
        locs =  M.fromList [ (i, (x, y))
                           | (x, is) <- zip [1..] grid
                           , (y, i) <- zip [1..] is
                           ]
        (ix, iy) = locs M.! locI
        (dx, dy) = (locX - ix, locY - iy)


main :: IO ()
main = do
    (coords, target, inp) <- fmap parse <$> input 0

    print $ solve1 inp
    print $ solve2 coords target inp

    -- mapM_ print $ layout2 inp
