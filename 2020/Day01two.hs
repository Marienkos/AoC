isRightSum :: (Int, Int, Int) -> Bool
isRightSum (x,y,z) = x + y + z == 2020

prodThair :: (Int, Int, Int) -> Int
prodThair (x,y,z) = x*y*z

allThairs :: [Int] -> [(Int, Int, Int)]
allThairs l = [(x,y,z) | x <- l, y <- l, z <- l]

solve :: String -> Int
solve = prodThair . (!! 0) . filter (isRightSum) . allThairs . map read . lines

main :: IO ()
main = readFile "input.txt" >>= print . solve
