module Lib (
    part1Solution,
    part2Solution,
)
where

import Data.List (nub)
import qualified Data.Set as S
import qualified Text.ParserCombinators.ReadP as P
import qualified Text.ParserCombinators.ReadPrec as PC
import Text.Read

data Button = Append Int | Mul Int | Div Int | Rep Char Char | Oct | Bksp deriving (Show)

instance Read Button where
    readPrec = do
        _ <- lift . P.char $ '['
        b <-
            ( do
                c1 <- lift P.get
                _ <- lift . P.string $ "->"
                c2 <- lift P.get
                return . Rep c1 $ c2
            )
                PC.<++ ( do
                            n <- readPrec
                            return . Append $ n
                       )
                PC.<++ ( do
                            _ <- lift . P.char $ '*'
                            n <- readPrec
                            return . Mul $ n
                       )
                PC.<++ ( do
                            _ <- lift . P.char $ '/'
                            n <- readPrec
                            return . Div $ n
                       )
                PC.<++ ( do
                            _ <- lift . P.string $ "oct"
                            return Oct
                       )
                PC.<++ ( do
                            _ <- lift . P.string $ "bksp"
                            return Bksp
                       )
        _ <- lift . P.char $ ']'
        return b

newtype Oven = Oven [Button] deriving (Show)

instance Read Oven where
    readPrec = lift . fmap Oven . P.many1 $ do
        b <- PC.readPrec_to_P readPrec 0
        _ <- P.skipSpaces
        return b

toOct :: Int -> Int
toOct x
    | x < 8 = x
    | otherwise = m + 10 * toOct n
  where
    (n, m) = x `divMod` 8

applyButton :: Int -> Button -> Int
applyButton x (Append y) = x * 10 + y
applyButton x (Mul y) = x * y
applyButton x (Div y) = x `div` y
applyButton x (Rep c1 c2) = read . fmap (\c -> if c == c1 then c2 else c) . show $ x
applyButton x Oct = toOct x
applyButton x Bksp
    | x < 10 = 0
    | otherwise = x `div` 10

part1Solution :: Oven -> Int
part1Solution (Oven bs) = sum . nub $ [x0] <> xs1 <> xs2 <> xs3
  where
    x0 = 0
    xs1 = fmap (applyButton x0) bs
    xs2 = [applyButton x b | x <- xs1, b <- bs]
    xs3 = [applyButton x b | x <- xs2, b <- bs]

anyButtons :: [Button] -> S.Set Int -> [Int] -> Int -> S.Set Int
anyButtons bs vals xs mx
    | null xs = vals
    | otherwise = anyButtons bs vals' xs' mx
  where
    xs' = [x' | x <- xs, b <- bs, let x' = applyButton x b, x' <= mx, x' `S.notMember` vals]
    vals' = S.union vals . S.fromList $ xs'

part2Solution :: Oven -> Int
part2Solution (Oven bs) = sum $ anyButtons bs S.empty [0] 9999
