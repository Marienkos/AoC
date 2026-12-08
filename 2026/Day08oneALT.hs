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
    psrt = read (x !! 1),
    plgt = read (x !! 2)
}

blk :: Int -> [Int]
blk n = [n..2*n-1]

posToBlk :: Int -> Int -> Int
posToBlk n p
    | div (n * (n+1)) 2 >= p = n
    | otherwise = posToBlk (n+1) p

newPos :: Int -> Int -> Int
newPos clgt n
    | x == 1 = 1
    | otherwise = (blk x) !! (div (x*(x+1)) 2 - (n-clgt))
    where x = posToBlk 1 (n-clgt)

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

main :: IO ()
main = readFile "input.txt" >>= print . get . parse . decode
