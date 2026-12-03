module Lib (
    part1Solution,
    part2Solution,
    parseArea,
)
where

import qualified Data.Vector as V

data Square = T | E deriving (Eq)

parseArea :: String -> V.Vector (V.Vector Square)
parseArea =
    V.fromList
        . fmap (V.fromList . fmap (\c -> if c == '#' then T else E))
        . lines

part1Solution :: V.Vector (V.Vector Square) -> Int
part1Solution area =
    length
        [ ()
        | n <- [1 .. hwmin - 1]
        , i <- [0 .. w - n - 1]
        , j <- [0 .. h - n - 1]
        , area V.! j V.! i == T
        , area V.! (j + n) V.! i == T
        , area V.! (j + n) V.! (i + n) == T
        , area V.! j V.! (i + n) == T
        ]
  where
    h = length area
    w = length . V.head $ area
    hwmin = min h w

part2Solution :: V.Vector (V.Vector Square) -> Int
part2Solution area =
    length
        [ ()
        | n <- [1 .. hwmin - 1]
        , m <- [0 .. hwmin - 1]
        , n + m < w
        , i <- [0 .. w - n - m - 1]
        , j <- [m .. h - n - 1]
        , area V.! j V.! i == T
        , area V.! (j + n) V.! (i + m) == T
        , area V.! (j + n - m) V.! (i + n + m) == T
        , area V.! (j - m) V.! (i + n) == T
        ]
  where
    h = length area
    w = length . V.head $ area
    hwmin = min h w
