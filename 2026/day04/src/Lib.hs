module Lib (
    part1Solution,
    part2Solution,
)
where

import Data.Maybe (fromMaybe)

tryInfer :: String -> Int -> [String]
tryInfer cs n =
    fromMaybe []
        . fmap (: [])
        . foldl' doer (Just . replicate n $ '?')
        . zip [0 ..]
        $ cs
  where
    doer :: Maybe String -> (Int, Char) -> Maybe String
    doer Nothing _ = Nothing
    doer mcs'@(Just cs') (i, c)
        | c == '?' = mcs'
        | c == c' = mcs'
        | c' == '?' = Just $ take j cs' <> [c] <> drop (j + 1) cs'
        | otherwise = Nothing
      where
        j = i `mod` (length cs')
        c' = cs' !! j

shortestPattern :: String -> String
shortestPattern cs =
    head
        . concat
        . fmap (tryInfer cs)
        $ [1 .. length cs]

part1Solution :: [String] -> Int
part1Solution = sum . fmap (length . shortestPattern)

part2Solution :: [String] -> Int
part2Solution = length . shortestPattern . concat
