main = do
    let seed = "abcde"
    let start = 60
    let length = 8
    let minLength = start + length
    let bigOffset = 100000000000000

    let pass = partOne start minLength seed
    putStrLn $ show pass

    let otherPass = partTwo (start + bigOffset) (minLength + bigOffset) length seed
    putStrLn $ show otherPass 

    return ()

partOne :: Int -> Int -> String -> String
partOne start min seed = 
    let pass = extend 1 min seed 
    in take (min - start) $ drop (start - 1) pass

partTwo :: Int -> Int -> Int -> String -> String
partTwo start min l seed =
    let pass = extend' 1 min seed
    in take l pass

add' :: String -> Int -> String
add' s n
    | n == 1 = s ++ [head s]
    | otherwise = shortS ++ (reverse $ take n shortS)
    where shortS = drop 1 s

extend' :: Int -> Int -> String -> String
extend' i min seed
    | i > min = seed
    | otherwise = extend (i + 1) min $ add' seed i

extend :: Int -> Int -> String -> String
extend i max seed
    | length seed > max = seed
    | otherwise = extend (i + 1) max $ add seed i

add :: String -> Int -> String
add s n
    | n == 1 = s ++ [head s]
    | otherwise = s ++ (reverse $ take n $ drop (n - 1) s)
