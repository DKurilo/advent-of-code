{-# LANGUAGE TupleSections #-}

module Lib (
    part1Solution,
    part2Solution,
    readManual,
)
where

import Control.Monad (join)
import Data.List (findIndex, intercalate, transpose)
import Data.List.Split (splitOn)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import qualified Data.Vector as V
import Debug.Trace (trace)

data Point = P {pX :: Int, pY :: Int} deriving (Eq, Show, Ord)

newtype Node = Node {unNode :: Int} deriving (Eq, Show, Ord)

data Manual = Manual
    { mGrid :: V.Vector (V.Vector Node)
    , mFixPoint1 :: (Node, Point)
    , mFixPoint2 :: (Node, Point)
    , mFixPoint3 :: (Node, Point)
    , mControlNode :: Node
    }
    deriving (Eq, Show)

readManual :: String -> Manual
readManual man =
    Manual
        { mGrid = V.fromList . fmap V.fromList $ grid
        , mFixPoint1 = fp1
        , mFixPoint2 = fp2
        , mFixPoint3 = fp3
        , mControlNode = cNode
        }
  where
    (css', css) = splitAt 7 . lines $ man
    extra = fmap read css'
    fp1 = (Node 1, P{pX = extra !! 0, pY = extra !! 1})
    fp2 = (Node 2, P{pX = extra !! 2, pY = extra !! 3})
    fp3 = (Node 3, P{pX = extra !! 4, pY = extra !! 5})
    cNode = Node . (!! 6) $ extra

    inputGraph = M.fromListWith (<>) . join . fmap (readLineParts . splitOn "-") $ css

    readLineParts :: [String] -> [(Node, S.Set Node)]
    readLineParts [] = []
    readLineParts [_] = []
    readLineParts (x : xs : _) = mainData : additionalData
      where
        mainData = (Node . read $ x, S.fromList . fmap (Node . read) . splitOn "," $ xs)
        additionalData = fmap (,S.singleton . fst $ mainData) . S.toList . snd $ mainData

    grid = buildGrid . findCorner $ inputGraph

    findCorner = fst . head . filter ((== 2) . length . snd) . M.toList

    buildTopRow :: Node -> [Node]
    buildTopRow corner = corner : buildTopRow' corner n
      where
        n = head . S.toList $ inputGraph M.! corner

    buildTopRow' :: Node -> Node -> [Node]
    buildTopRow' prevNode n
        | S.size ns == 1 = [n]
        | otherwise = n : buildTopRow' n nextNode
      where
        ns = S.filter (\n' -> n' /= prevNode) $ inputGraph M.! n
        nextNode = head . S.toList . S.filter (\n' -> (S.size $ inputGraph M.! n') < 4) $ ns

    buildRow :: S.Set Node -> Node -> [Node]
    buildRow prevRow corner = corner : buildRow' prevRow corner n
      where
        n =
            head
                . S.toList
                . S.filter (\n' -> n' `S.notMember` prevRow && (S.size . S.intersection (inputGraph M.! n')) prevRow > 0)
                $ inputGraph M.! corner

    buildRow' :: S.Set Node -> Node -> Node -> [Node]
    buildRow' prevRow prevNode n
        | S.null ns = [n]
        | otherwise = n : buildRow' prevRow n nextNode
      where
        ns =
            S.filter
                ( \n' ->
                    n' /= prevNode
                        && n' `S.notMember` prevRow
                        && (S.size . S.intersection (inputGraph M.! n')) prevRow > 0
                )
                $ inputGraph M.! n
        nextNode = head . S.toList $ ns

    buildGrid :: Node -> [[Node]]
    buildGrid corner = topRow : buildGrid' (S.fromList topRow) topRow corner'
      where
        topRow = buildTopRow corner
        corner' = head . S.toList . S.filter (`notElem` topRow) . (M.! corner) $ inputGraph

    buildGrid' :: S.Set Node -> [Node] -> Node -> [[Node]]
    buildGrid' added prevRow corner = case mbCorner of
        Just corner' -> row : buildGrid' (S.union added . S.fromList $ row) row corner'
        Nothing -> [row]
      where
        row = buildRow (S.fromList prevRow) corner
        mbCorner = S.lookupMin . S.filter (`S.notMember` added) . S.filter (`notElem` row) . (M.! corner) $ inputGraph

part1Solution :: Manual -> Int
part1Solution m = unNode $ mGrid m V.! (h `div` 2) V.! (w `div` 2)
  where
    w = V.length . V.head . mGrid $ m
    h = V.length . mGrid $ m

part2Solution :: Manual -> (Int, Int)
part2Solution m
    | null rightShifts = (-1, -1)
    | otherwise = (pX controlCoord, pY controlCoord)
  where
    rotate = transpose . fmap reverse
    grid = fmap V.toList . V.toList . mGrid $ m
    grid90 = rotate grid
    grid180 = rotate grid90
    grid270 = rotate grid180
    grid' = fmap reverse grid
    grid90' = rotate grid'
    grid180' = rotate grid90'
    grid270' = rotate grid180'

    grids = [grid, grid90, grid180, grid270, grid', grid90', grid180', grid270']

    fps = [mFixPoint1 m, mFixPoint2 m, mFixPoint3 m]
    shifts = fmap (\g -> fmap (\(n, p) -> (getShift g n p, g)) fps) grids
    rightShifts = filter shiftsAreSame shifts
    (bestShift, bestGrid) = head . head $ rightShifts
    controlCoord = getShift bestGrid (mControlNode m) bestShift

    getShift :: [[Node]] -> Node -> Point -> Point
    getShift g n p = P{pX = x' - pX p, pY = y' - pY p}
      where
        y' = fromMaybe 100000 . findIndex (elem n) $ g
        x' = fromMaybe 100000 . findIndex (== n) . (!! y') $ g

    shiftsAreSame :: [(Point, a)] -> Bool
    shiftsAreSame [] = True
    shiftsAreSame ((p, _) : ps) = all ((== p) . fst) ps
