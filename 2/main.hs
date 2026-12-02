import System.Environment
import Data.Foldable
import Data.Ord
main = do
    (input:_) <- getArgs

    putStrLn (show (resultisise "obbvb" 'r'))
    putStrLn (show (resultisise "roygbv" 'r'))
    putStrLn (show (resultisise "vbgyor" 'r'))
    putStrLn (show (resultisise "vvvvvv" 'r'))

    putStrLn "unoptimised^ optimisedv"

    putStrLn (show (optimise "rybryb" 'r'))
    putStrLn (show (optimise "vrvbvg" 'r'))
    putStrLn (show (optimise "groovyyoyo" 'r'))
    putStrLn (show (optimise "roygbvroygbvroygbv" 'r'))

    putStrLn (show (resultisise input 'r'))
    putStrLn (show (optimise input 'r'))

    return ()

optimise :: String -> Char -> Int
optimise [] _ = 0
optimise (x:xs) s
    | length xs == 0 = stepCount s x
    | s == x = 6 + optimise xs s
    | let y = (x : xs)
          ys = map (\z -> (stepCount s z, z)) y
          (step,spot) = maximum ys
        = step + (optimise (removeAt (indexOf y spot) y) spot)

resultisise :: String -> Char -> Int
resultisise [] _ = 0
resultisise (x:xs) s = (stepCount s x) + (resultisise xs x)

stepCount :: Char -> Char -> Int
stepCount ' ' _ = 0
stepCount _ ' ' = 0
stepCount start goal
    | start == goal = 6
    | let path = waypoints
          startIndex = indexOf path start
          goalIndex = indexOf (drop (startIndex + 1) path) goal
        = goalIndex + 1

indexOf :: (Eq a) => [a] -> a -> Int
indexOf [] _ = -1
indexOf x i = if not (i `elem` x) then -1 
    else
        let xs = takeWhile (\y -> y /= i) x
        in length xs

removeAt :: Int -> [a] -> [a]
removeAt n xs =
  let (before, rest) = splitAt n xs
  in before ++ drop 1 rest

waypoints :: String
waypoints = cycle "roygbv"
