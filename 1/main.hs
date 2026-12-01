import System.IO
import Text.Printf (printf)
import GHC.Internal.Text.Read
import Data.Maybe

main = do
    contents <- readFile "./input.txt"
    let sp = split contents '\n'
    let nums = conv sp

    let sortedUnique = quicksort (uniqueCount nums)

    let topThree = map (\x -> fst x) (take 3 (reverse sortedUnique))
    let btmThree = map (\x -> fst x) (take 3 sortedUnique)

    putStrLn "Top 3"
    putStrLn (show topThree)

    putStrLn "Bottom 3"
    putStrLn (show btmThree)

    let topResult = resultisise topThree
    let btmResult = resultisise btmThree

    putStrLn (show topResult)
    putStrLn (show btmResult)

    return ()

resultisise :: [Int] -> Int
resultisise [] = 0
resultisise xs = foldl (\acc x -> acc * x) 1 xs

uniqueCount :: [Int] -> [(Int,Int)]
uniqueCount [] = []
uniqueCount x = let u = unique x
    in map (\y -> gamer y x) u

quicksort :: [(Int,Int)] -> [(Int,Int)]  
quicksort [] = []  
quicksort (x:xs) = 
    let smallerSorted = quicksort [a | a <- xs, snd a <= snd x]  
        biggerSorted = quicksort [a | a <- xs, snd a > snd x]  
    in  smallerSorted ++ [x] ++ biggerSorted  

gamer :: Int -> [Int] -> (Int,Int)
gamer x [] = (x,0)
gamer x l
    | x <= 0 = (0,0)
    | otherwise = let c = count' l x
        in (x, c)

unique :: (Eq a) => [a] -> [a]
unique [] = []
unique (x:xs)
    | xs `has` x = unique xs
    | otherwise = x : unique xs

has :: (Eq a) => [a] -> a -> Bool
has [] _ = False
has l a = a `elem` l

count' :: Eq a => [a] -> a -> Int
count' [] _ = 0
count' (x:xs) q
    | q == x = 1 + (count' xs q)
    | otherwise = count' xs q

conv :: [String] -> [Int]
conv [] = []
conv i = filter (\a -> a > 0) (map parse' i)

parse' :: String -> Int
parse' "" = -1
parse' t = let n = readMaybe t
            in if isNothing n then -1 else fromJust n

split :: String -> Char -> [String]
split "" _ = []
split xs c = let (ys, zs) = break (== c) xs
             in if null zs then [ys] else ys : split (tail zs) c
