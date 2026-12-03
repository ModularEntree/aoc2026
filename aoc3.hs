import System.IO
import Control.Monad 
import Data.List (transpose)

main:: IO ()
main = do
  contents <- readFile "aoc3_input.txt"
  let treeMap = lines contents
  putStrLn $ show $ countSquares treeMap
  putStrLn $ show $ countRotatedSquares treeMap


type TreeMap = [[Char]]
data Direction = DirUp | DirRight | DirDown | DirLeft


grass :: Char
grass = '.'
tree :: Char
tree = '#'


enumMap:: (Int -> a -> b) -> [a] -> [b]
enumMap = enumMapWithIndex 0
    where
        enumMapWithIndex _ _ [] = []
        enumMapWithIndex i f (x:xs) = f i x : enumMapWithIndex (i + 1) f xs

giveTreeIndexes:: [Char] -> [Int]
giveTreeIndexes = flip giveTreeIndexesRec 0
    where
        giveTreeIndexesRec [] _ = []
        giveTreeIndexesRec (x:xs) i = if x == tree 
                                        then i : giveTreeIndexesRec xs (i + 1)
                                        else giveTreeIndexesRec xs (i + 1)

countSquares:: TreeMap -> Int
countSquares treeMap = sum $ enumMap (\row line -> throughLine row 0 line) treeMap
    where
        isInBounds:: Int -> Int -> Bool
        isInBounds i j = 0 <= i && i < length treeMap && 0 <= j && j < length (treeMap !! 0)

        throughLine:: Int -> Int -> [Char] -> Int
        throughLine _ _ [] = 0
        throughLine row col (x:xs) = if x == grass
                                then throughLine row (col + 1) xs
                                else (sum $ flip map (giveTreeIndexes xs) $ \i -> isThereTree DirDown (i + 1) row (col + i + 1)) + throughLine row (col + 1) xs

        isThereTree:: Direction -> Int -> Int -> Int -> Int
        isThereTree DirDown sqLen i j = if isInBounds i j && (treeMap !! i !! j) == tree then isThereTree DirLeft sqLen (i - sqLen) j else 0
        isThereTree DirLeft sqLen i j = if isInBounds i j && (treeMap !! i !! j) == tree then isThereTree DirUp sqLen i (j - sqLen) else 0
        isThereTree DirUp sqLen i j = if isInBounds i j && (treeMap !! i !! j) == tree then 1 else 0

countRotatedSquares:: TreeMap -> Int
countRotatedSquares treeMap = sum $ flip enumMap treeMap $ \row line -> sum $ flip enumMap line $ \col x -> if x == tree then goRight row col (0, 0) else 0
    where
        isInBounds:: Int -> Int -> Bool
        isInBounds i j = 0 <= i && i < length treeMap && 0 <= j && j < length (treeMap !! 0)

        isThereTree:: Int -> Int -> Bool
        isThereTree i j = isInBounds i j && treeMap !! i !! j == tree

        goRight:: Int -> Int -> (Int, Int) -> Int
        goRight i j (a, b) = if not $ isInBounds i j then 0 else goRight (i + 1) j (a + 1, b) + goDown i (j + 1) (a, b + 1)

        goDown:: Int -> Int -> (Int, Int) -> Int
        goDown i j (a, b) = if not $ isInBounds i j 
                                then 0
                                else if isThereTree i j then checkTree i j (a, b) + goDown i (j + 1) (a, b + 1) else goDown i (j + 1) (a, b + 1)
        
        checkTree:: Int -> Int -> (Int, Int) -> Int
        checkTree i j (a, b) = if isThereTree (i - b) (j + a) && isThereTree (i - b - a) (j + a - b) then 1 else 0
