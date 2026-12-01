import Data.List (sort)

main :: IO ()
main = do
  -- TODO: Read input from a file. The current solution is correct, but I putted input inside just in plain text, because I didn't have local haskell instalation. At home, I will read input from file using Monads.
  let input = []
  putStrLn $ show $ threeMostCommonProduct input
  putStrLn $ show $ threeLeastCommonProduct input
  

compactNonUnique:: [Int] -> [(Int, Int)]
compactNonUnique (y:ys) = compactNonUniqueInner ys (y, 1)
  where
    compactNonUniqueInner :: [Int] -> (Int, Int) -> [(Int, Int)]
    compactNonUniqueInner [] _ = []
    compactNonUniqueInner (y:ys) (-1, 0) = compactNonUniqueInner ys (y, 1)
    compactNonUniqueInner (y:ys) (n, f) = if y == n then compactNonUniqueInner ys (n, f + 1) else (n, f) : compactNonUniqueInner ys (y, 1)


quickSort:: [(Int, Int)] -> [Int]
quickSort [] = []
quickSort ((n, f):ys) = quickSort (filter (\z -> snd z <= f) ys) ++ [n] ++ quickSort (filter (\z -> snd z > f) ys)


freqSort:: [Int] -> [Int]
freqSort x = quickSort $ compactNonUnique $ sort x


threeMostCommonProduct:: [Int] -> Int
threeMostCommonProduct x = product $ take 3 $ reverse $ freqSort x


threeLeastCommonProduct:: [Int] -> Int
threeLeastCommonProduct x = product $ take 3 $ freqSort x