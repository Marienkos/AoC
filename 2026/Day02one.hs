decode :: Char -> Int
decode 'r' = 0
decode 'o' = 1
decode 'y' = 2
decode 'g' = 3
decode 'b' = 4
decode 'v' = 5

operate :: [Int] -> Int
operate [a] = 0
operate (a:b:xs)
    | a < b = b - a + operate (b:xs)
    | otherwise = b - a + 6 + operate (b:xs)

solve :: [Char] -> Int
solve = operate . ([0] ++) . map decode . init

main :: IO ()
main = readFile "input.txt" >>= print . solve