decode :: [String] -> [(String, Int)]
decode [] = []
decode (x:xs) = (x, length $ filter (== x) (x:xs)) : decode (filter (/= x) xs)

threeWayMin :: [(String, Int)] -> [Int]
threeWayMin [(a1, a2), (b1, b2), (c1, c2)] = [read a1, read b1, read c1]
threeWayMin (a@(a1, a2) : b@(b1, b2) : c@(c1, c2) : d@(d1, d2) : xs)
    | d2 < a2 && a2 == (maximum [a2, b2, c2]) = threeWayMin (d:b:c:xs)
    | d2 < b2 && b2 == (maximum [a2, b2, c2]) = threeWayMin (a:d:c:xs)
    | d2 < c2 && c2 == (maximum [a2, b2, c2]) = threeWayMin (a:b:d:xs)
    | otherwise = threeWayMin (a:b:c:xs)

solve :: [Char] -> Int
solve =  product . threeWayMin . decode . lines

main :: IO ()
main = readFile "input.txt" >>= print . solve