data Input = Input {
    seed :: String,
    cglt :: Int,
    psrt :: Int,
    plgt :: Int
} deriving Show

decode :: [Char] -> [String]
decode x = map (drop 2 . dropWhile (/= ':')) $ lines x

parse :: [String] -> Input
parse x = Input {
    seed = x !! 0,
    cglt = length (x !! 0),
    psrt = read (x !! 1) + 100000000000000,
    plgt = read (x !! 2)
}

blk :: Int -> [Int]
blk n = [n..2*n-1]

isqrt :: Int -> Int
isqrt = floor . sqrt . (fromIntegral :: Int -> Double)

posToBlk :: Int -> Int
posToBlk p
  | p <= 1    = 1
  | otherwise = (isqrt (8*p - 7) + 1) `div` 2

newPos :: Int -> Int -> Int
newPos clgt n
    | x == 1 = 1
    | otherwise = (blk x) !! (div (x*(x+1)) 2 - (n-clgt))
    where x = posToBlk (n-clgt)

check :: Int -> [Int] -> Bool
check _ [] = False
check clgt (x:xs)
    | x > clgt = True
    | otherwise = check clgt xs

safeNewPos :: Int -> Int -> Int
safeNewPos clgt n
    | n > clgt = newPos clgt n
    | otherwise = n

passPos :: Int -> [Int] -> [Int]
passPos clgt pass
    | check clgt pass = passPos clgt $ map (safeNewPos clgt) pass
    | otherwise = pass

recode :: Input -> Int -> Char
recode x n = (seed x) !! (n-1)

get :: Input -> String
get x = map (recode x) $ passPos (cglt x) [psrt x..psrt x + plgt x - 1]

solve :: [Char] -> String
solve = get . parse . decode

main :: IO ()
main = readFile "input.txt" >>= print . solve
