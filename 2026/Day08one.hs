decode :: [Char] -> [String]
decode x = map (drop 2 . dropWhile (/= ':')) $ lines x

parse :: [String] -> (String, Int, Int)
parse x = (x !! 0, read (x !! 1), read (x !! 2))

gen :: Int -> (String, Int, Int) -> String
gen n (seed, srt, lgt)
    | length seed >= srt + lgt = take lgt $ drop (srt-1) seed
    | otherwise = gen (n+1) (seed ++ (reverse $ take (n+1) $ drop n seed), srt, lgt)

solve :: [Char] -> String
solve = gen 0 . parse . decode

main :: IO ()
main = readFile "input.txt" >>= print . solve