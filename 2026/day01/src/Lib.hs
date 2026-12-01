{-# LANGUAGE TupleSections #-}

module Lib (
    part1Solution,
    part2Solution,
)
where

import Data.List (sortBy)
import qualified Data.Map as M

commmonSolution :: (Int -> Int -> Ordering) -> [Int] -> Int
commmonSolution f =
    product
        . take 3
        . map fst
        . sortBy (\x y -> f (snd x) (snd y))
        . M.toList
        . M.fromListWith (+)
        . map (,1)

part1Solution :: [Int] -> Int
part1Solution = commmonSolution (\x y -> compare y x)

part2Solution :: [Int] -> Int
part2Solution = commmonSolution compare
