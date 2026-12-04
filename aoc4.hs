import Data.List (elemIndex, isPrefixOf)
import Data.Maybe (isNothing)

type Barcode = String

main :: IO ()
main = do
  let testInput = ["rgbrgbrgbr", "?rv", "o??v???y", "??bg?v??", "??b?????", "???"]
  putStrLn $ show $ countInstructions testInput

  putStrLn $ show $ countInstructions [testInput !! 0] == 3
  putStrLn $ show $ countInstructions [testInput !! 1] == 2
  putStrLn $ show $ countInstructions [testInput !! 2]
  putStrLn $ show $ flipCode 5 "o??v???y"
  putStrLn $ show $ flipCode 2 "?vy?o"
  putStrLn $ show $ countInstructions [testInput !! 2] == 5
  putStrLn $ show $ countInstructions [testInput !! 3] == 4
  putStrLn $ show $ countInstructions [testInput !! 4] == 1
  putStrLn $ show $ countInstructions [testInput !! 5] == 1

  putStrLn $ show $ countInstructions testInput == 16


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


uncycle:: Eq a => [a] -> [a]
uncycle series = head [ p | n <- [1..], let p = take n series, isPrefixOf p $ drop n series ]


countInstructions:: [Barcode] -> Int
countInstructions codes = sum $ flip map codes $ \code -> length $ tryFlip $ trimCode code 
  where
    trimCode:: Barcode -> Barcode
    trimCode [] = "r"
    trimCode ('?':xs) = trimCode xs
    trimCode l = if last l == '?' then trimCode $ reverse l else l
    
isThereIllegible:: Barcode -> Bool
isThereIllegible code = not $ isNothing $ elemIndex '?' code
    
isInBounds:: Barcode -> Int -> Bool
isInBounds code i = 0 <= i && i < length code
    
flipCode:: Int -> Barcode -> Barcode
flipCode mid code = if length code `mod` 2 == 0 
                    then take (length code - mid) code ++ flipCodeRec (length code - mid) (length code - 1) code
                    else take (length code - mid) code ++ flipCodeRec (length code - mid) (length code - 1) code
  where
    flipCodeRec:: Int -> Int -> Barcode -> Barcode
    flipCodeRec i j code = if i >= length code
                            then []
                            else if code !! j == '?'
                                  then code !! i : flipCodeRec (i + 1) (j - 1) code
                                  else code !! j : flipCodeRec (i + 1) (j - 1) code

canFlip:: Int -> Barcode -> Bool
canFlip mid code = if length code `mod` 2 == 0 
                    then canFlipRec (mid - 1) (mid) code
                    else canFlipRec (mid - 1) (mid + 1) code
  where
    canFlipRec i j code = if (not $ isInBounds code i) || (not $ isInBounds code j)
                            then True
                            else 
                              if (code !! i == '?' && code !! j /= '?') || (code !! j == '?' && code !! i /= '?') || (code !! j == '?' && code !! i == '?')
                                then True && canFlipRec (i - 1) (i + 1) code
                                else False

findInstruction:: Barcode -> Barcode
findInstruction [] = "r"
findInstruction l = (uncycle . cycle) l

tryFlip:: Barcode -> Barcode
tryFlip code = tryFlipRec (length code `div` 2) code
  where
    tryFlipRec i code = if not $ isThereIllegible code
                          then findInstruction code 
                          else if canFlip i code 
                                then tryFlip $ flipCode i code
                                else tryFlipRec (i + 1) code