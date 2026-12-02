module Lib (
    part1Solution,
    part2Solution,
    colorToPos,
)
where

import Data.Function (on)
import Data.List (delete, maximumBy)

colorToPos :: Char -> Int
colorToPos 'r' = 0
colorToPos 'o' = 1
colorToPos 'y' = 2
colorToPos 'g' = 3
colorToPos 'b' = 4
colorToPos 'v' = 5
colorToPos _ = 100000

distance :: Int -> Int -> Int
distance x y
    | y > x = y - x
    | otherwise = y + 6 - x

part1Solution :: [Int] -> Int
part1Solution xs = sum . zipWith distance (0 : xs) $ xs

part2Solution :: [Int] -> Int
part2Solution xs =
    part1Solution
        . reverse
        . (\(ys, _, _) -> ys)
        . foldl' (\acc _ -> next acc) ([], xs, 0)
        $ xs
  where
    next :: ([Int], [Int], Int) -> ([Int], [Int], Int)
    next (newpr, ys, x) = (y : newpr, delete y ys, y)
      where
        y = maximumBy (compare `on` distance x) ys
