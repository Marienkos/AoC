decode :: [String] -> [(String, Int)]
decode [] = []
decode (x:xs) = (x, length $ filter (== x) (x:xs)) : decode (filter (/= x) xs)

threeWayMax :: [(String, Int)] -> [Int]
threeWayMax [(a1, a2), (b1, b2), (c1, c2)] = [read a1, read b1, read c1]
threeWayMax (a@(a1, a2) : b@(b1, b2) : c@(c1, c2) : d@(d1, d2) : xs)
    | d2 > a2 && a2 == (minimum [a2, b2, c2]) = threeWayMax (d:b:c:xs)
    | d2 > b2 && b2 == (minimum [a2, b2, c2]) = threeWayMax (a:d:c:xs)
    | d2 > c2 && c2 == (minimum [a2, b2, c2]) = threeWayMax (a:b:d:xs)
    | otherwise = threeWayMax (a:b:c:xs)

solve :: [Char] -> Int
solve =  product . threeWayMax . decode . lines

main :: IO ()
main = readFile "input.txt" >>= print . solve
