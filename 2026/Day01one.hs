decode :: [String] -> [(String, Int)]
decode [] = []
decode (x:xs) = (x, length $ filter (== x) (x:xs)) : decode (filter (/= x) xs)

threeWayMax :: [(String, Int)] -> [Int]
threeWayMax [a, b, c] = [read $ fst a, read $ fst b, read $ fst c]
threeWayMax (a:b:c:d:xs)
    | snd d > snd a = threeWayMax (d:b:c:xs)
    | snd d > snd b = threeWayMax (a:d:c:xs)
    | snd d > snd c = threeWayMax (a:b:d:xs)
    | otherwise = threeWayMax (a:b:c:xs)

solve :: [Char] -> Int
solve =  product . threeWayMax . decode . lines

main :: IO ()
main = readFile "input.txt" >>= print . solve
