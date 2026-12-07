compChar :: [Char] -> Bool
compChar [] = True
compChar [_] = True
compChar ('?':xs) = compChar xs
compChar (x:'?':xs) = compChar (x:xs)
compChar (a:b:xs) = (a == b) && compChar (b:xs)

myHead :: [Char] -> Char
myHead [] = '?'
myHead (x:_) = x

transpose :: [[Char]] -> [[Char]]
transpose ([]:_) = []
transpose x = (map myHead x) : transpose (map (drop 1) x)

comp :: [String] -> Bool
comp x = and $ map compChar $ transpose x

cut :: Int -> String -> [String]
cut _ [] = []
cut n x = take n x : cut n (drop n x)

insts :: Int -> String -> Int
insts n x
    | comp (cut n x) = n
    | otherwise = insts (n+1) x

solve :: [Char] -> Int
solve = insts 1 . concat . map (drop (-1)) . lines

main :: IO ()
main = readFile "input.txt" >>= print . solve