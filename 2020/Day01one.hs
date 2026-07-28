isRightSum :: (Int, Int) -> Bool
isRightSum (x,y) = x + y == 2020

prodPair :: (Int, Int) -> Int
prodPair (x,y) = x*y

allPairs :: [Int] -> [(Int, Int)]
allPairs l = [(x,y) | x <- l, y <- l]

solve :: String -> Int
solve = prodPair . (!! 0) . filter (isRightSum) . allPairs . map read . lines

main :: IO ()
main = readFile "input.txt" >>= print . solve
