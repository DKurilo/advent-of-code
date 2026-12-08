{-# LANGUAGE TupleSections #-}

module Lib (
    part1Solution,
    part2Solution,
    readManual,
)
where

import Control.Monad (join)
import Data.List.Split (splitOn)
import qualified Data.Map as M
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
    cNode = Node . (!! 5) $ extra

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
        n = head . S.toList . S.filter (\n' -> (S.size . S.intersection (inputGraph M.! n')) prevRow > 0) $ inputGraph M.! corner

    buildRow' :: S.Set Node -> Node -> Node -> [Node]
    buildRow' prevRow prevNode n
        | S.null ns = [n]
        | otherwise = n : buildRow' prevRow n nextNode
      where
        ns =
            S.filter
                ( \n' ->
                    n' /= prevNode
                        && n `S.notMember` prevRow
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
    buildGrid' added prevRow corner

part1Solution :: Manual -> Int
part1Solution m = unNode $ mGrid m V.! (h `div` 2) V.! (w `div` 2)
  where
    w = V.length . V.head . mGrid $ m
    h = V.length . mGrid $ m

part2Solution :: Manual -> String
part2Solution = show . length . mGrid
