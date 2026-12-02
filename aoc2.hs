import System.IO
import Control.Monad 
import Data.List (elemIndex)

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


setElem:: [a] -> Int -> a -> [a]
setElem (x:xs) 0 val = val : xs
setElem (x:xs) = x : setElem xs


rearrange:: String -> String
rearrange [] = []
rearrange l = elemIndex (head l) l : rearrange tail l
    where
        
        swap:: [a] -> Int -> Int -> [a]


distance:: [Char] -> Char -> Int
distance [] _ = 0
distance (search:xs) curr = distanceFromPoint curr search + distance xs search