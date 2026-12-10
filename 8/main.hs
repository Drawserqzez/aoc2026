main = do
    let seed = "abcde"
    let start = 60
    let length = 8
    let minLength = start + length

    let fullSeed = extend 1 minLength seed
    let pass = take length $ drop (start - 1) fullSeed

    putStrLn $ show fullSeed 
    putStrLn $ show pass

    return ()

extend :: Int -> Int -> String -> String
extend i max seed
    | length seed > max = seed
    | otherwise = extend (i + 1) max $ add seed i

add :: String -> Int -> String
add s n
    | n == 1 = s ++ [head s]
    | otherwise = s ++ (reverse $ take n $ drop (n - 1) s)
