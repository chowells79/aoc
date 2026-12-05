#!/usr/bin/env cabal
{- cabal:
build-depends: base, containers
-}

import Text.ParserCombinators.ReadP
import Data.Char (isDigit)
import Control.Applicative ((<|>))

import Numeric (showOct)
import Control.Monad (replicateM)
import Data.List (nub)

import qualified Data.Set as S


input :: Int -> IO String
input n = readFile name
  where
    name | n == 0 = "input/05.txt"
         | otherwise = "example/05-" ++ show n ++ ".txt"

data Button
    = Lit String
    | Mult String
    | Div String
    | Replace String String
    | Oct
    | Backspace
    deriving (Ord, Eq, Show)

parse :: String -> [Button]
parse s = case readP_to_S full s of
            [(x, "")] -> x
            x -> error $ "Parse error: " ++ (show x)
  where
    full = many1 (button <* skipSpaces) <* eof

    button = char '[' *> mid <* char ']'
    mid =
        Lit <$> digit <|>
        Mult <$ char '*' <*> digit <|>
        Div <$ char '/' <*> digit <|>
        Replace <$> digit <* string "->" <*> digit <|>
        Oct <$ string "oct" <|>
        Backspace <$ string "bksp"

    digit = pure <$> satisfy isDigit

interpret :: Button -> String -> String
interpret button str = clean $ case button of
    Lit  n                -> if str == "0" then n else str ++ n
    Mult n                -> show $ read str * read n
    Div  n                -> show $ read str `div` read n
    Replace (s:[]) (t:[]) -> map (\d -> if d == s then t else d) str
    Oct                   -> showOct (read str) []
    Backspace             -> if length str < 2 then "0" else init str
  where
    clean out = if length out > 4 then str else out

interpretProgram :: [Button] -> String
interpretProgram = ($ "0") . foldr (.) id . map interpret


solve1 :: [Button] -> Int
solve1 = sum . nub . map (read . interpretProgram) . replicateM 3

solve2 :: [Button] -> Int
solve2 buttons = sum . map read $ go S.empty (S.singleton "0")
  where
    go seen pending = case S.minView pending of
        Nothing -> []
        Just (m, pending') -> m : go seen' pending''
          where
            seen' = S.insert m seen
            pending'' = S.union pending' $ S.difference next seen'
            next = S.fromList [ interpret b m | b <- buttons ]

main :: IO ()
main = do
    inp <- parse <$> input 0
    print $ solve1 inp
    print $ solve2 inp
