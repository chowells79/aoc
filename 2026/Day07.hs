#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers, hmatrix
-}
import Text.ParserCombinators.ReadP
import Data.Char (isDigit, isAlpha)


import Data.Map.Lazy (Map)
import qualified Data.Map.Lazy as M

import qualified Data.Set as S


import Numeric.LinearAlgebra


input :: Int -> IO String
input n = readFile name
  where
    name | n == 0 = "input/07.txt"
         | otherwise = "example/07-" ++ show n ++ ".txt"

data Location
    = Absolute (Int, Int)
    | Relative (Int, Int) String
    | Between String String
    deriving (Ord, Eq, Show)

parse :: String -> [(String, Location)]
parse s = case readP_to_S full s of
            [(x, "")] -> x
            x -> error $ "Parse error: " ++ (show x)
  where
    full = many1 line <* eof

    line = (,) <$> name <* string " is " <*> (a +++ r +++ b) <* skipSpaces
    a = Absolute <$ string "at " <*> point
    r = Relative <$> vec <* string " from " <*> name
    b = Between <$ string "between " <*> name <* string " and " <*> name

    name = munch1 isAlpha
    point = (,) <$> num <* char ',' <*> num
    vec = (,) <$> offset <* char ',' <*> offset

    offset = ((id <$ char '+') +++ (negate <$ char '-')) <*> num
    num = fromInteger . read <$> munch1 isDigit


toMatrices
    :: [(String, Location)]
    -> (Map String Int, Matrix Double, Matrix Double)
toMatrices locs = (indices, rhs, lhs)
  where
    indices = M.fromList $ zip indexNames [0..]
    indexNames = S.toList . S.delete "r" . S.unions . map M.keysSet $ equations

    equations = concatMap toEq locs
    toEq (a, Absolute (x, y)) =
        [ M.fromList [ (a ++ "x", 1), ("r", fromIntegral x) ]
        , M.fromList [ (a ++ "y", 1), ("r", fromIntegral y) ]
        ]
    toEq (a, Relative (x, y) b) =
        [ M.fromList [ (a ++ "x", 1), (b ++ "x", -1), ("r", fromIntegral x) ]
        , M.fromList [ (a ++ "y", 1), (b ++ "y", -1), ("r", fromIntegral y) ]
        ]
    toEq (a, Between b c) =
        [ M.fromList [ (a ++ "x", 2), (b ++ "x", -1), (c ++ "x", -1), ("r", 0) ]
        , M.fromList [ (a ++ "y", 2), (b ++ "y", -1), (c ++ "y", -1), ("r", 0) ]
        ]

    rhs =
        (length equations >< length indexNames)
        [ v
        | coefs <- equations
        , v <- map (\n -> M.findWithDefault 0 n coefs) indexNames
        ]

    lhs = (length equations >< 1) $ map (M.! "r") equations

solve :: [String] -> [(String, Location)] -> [(Int, Int)]
solve targets locs =
    [ (round x, round y)
    | target <- targets
    , let x = solutions ! (indices M.! (target ++ "x")) ! 0
          y = solutions ! (indices M.! (target ++ "y")) ! 0
    ]

  where
    (indices, lhs, rhs) = toMatrices locs
    solutions = linearSolveSVD lhs rhs


main :: IO ()
main = do
    let mode = 0
    inp <- parse <$> input mode
    let locs | mode == 0 = ["SHOVEL", "X"]
             | otherwise = ["SHOVEL"]

    mapM_ print $ solve locs inp
