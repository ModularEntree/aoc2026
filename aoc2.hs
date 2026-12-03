import System.IO
import Control.Monad 
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)

main:: IO ()
main = do
  contents <- readFile "aoc2_input.txt"
  putStrLn $ show $ distance contents 'r'
  putStrLn $ show $ flip distance 'r' $ rearrange contents

-- roygbv
stepString:: String
stepString = "roygbv"

distanceFromPoint:: Char -> Char -> Int
distanceFromPoint a b = if a == b 
                            then length stepString
                            else step stepString (flip elemIndex stepString a) b
    where
        step:: [Char] -> Maybe Int -> Char -> Int
        step _ Nothing _ = 0
        step xs (Just i) b = if (xs !! i) == b 
                                then 0 
                                else 1 + step xs (Just $ (i + 1) `mod` length xs) b


priorityList:: Char -> [Char]
priorityList c = prior c stepString
    where 
        prior:: Char -> [Char] -> [Char]
        prior ch str = if last str == ch 
                        then reverse str 
                        else prior ch $ rotate str
        rotate:: [Char] -> [Char]
        rotate s = take (length s) $ tail $ cycle s


swap:: [a] -> Int -> Int -> [a]
swap l x y = innerSwap l ii jj
    where
        ii = (min x y)
        jj = (max x y)

        n = l !! ii
        k = l !! jj

        innerSwap [] _ _ = []
        innerSwap (_:xs) _ 0 = n : xs
        innerSwap (_:xs) 0 j = k : innerSwap xs (-1) (j - 1)
        innerSwap (x:xs) i j = x : innerSwap xs (i - 1) (j - 1)


rearrange:: String -> String
rearrange [] = []
rearrange l = head l : (rearrange $ tail rearranged)
    where
        rearranged = head l : (swap (tail l) 0 $ findSwappable (tail l) $ priorityList (head l))

        findSwappable:: [Char] -> [Char] -> Int
        findSwappable _ [] = 0
        findSwappable ll (search:ys) = if pos /= -1
                                        then pos
                                        else findSwappable ll ys
            where
                pos = fromMaybe (-1) $ elemIndex search ll


distance:: [Char] -> Char -> Int
distance [] _ = 0
distance (search:xs) curr = distanceFromPoint curr search + distance xs search