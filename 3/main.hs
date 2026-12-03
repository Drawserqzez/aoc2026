import System.Environment
import Data.List
import Data.Maybe (isNothing)
import GHC.Internal.Data.Maybe

-- ......
-- .#....
-- ....#.
-- ......
-- #.....
-- ...#..

main = do
    input <- readFile "./input.txt"

    let splitLines = split input '\n' 

    let coords = makeMap splitLines 0

    let x = Coord 1 1; y = Coord 4 2;

    let d = delta x y
    let bd = shiftCounterClockwise d
    let fd = shiftClockwise d

    putStrLn $ show $ d
    putStrLn $ show $ combine x bd
    putStrLn $ show $ combine y fd

    -- let normal        = checkSquares coords
    -- let rotated       = checkRotations coords
    -- let betterRotated = rotSqrs coords
    -- putStrLn $ show betterRotated 
    --
    -- putStrLn $ show $ normal
    -- putStrLn $ show $ rotated 
    -- putStrLn $ show $ uniqueCount $ betterRotated 
    return ()

root :: Coord -> [Coord] -> Int
root _ [] = 0
root x (y:ys) =
    let d  = delta x y
        bd = shiftCounterClockwise d
        fd = shiftClockwise d
    in 0


rotation :: [Coord] -> Int
rotation [] = 0
rotation coords = 0
    -- map (\x -> ) coords
    
    

checkSquares :: [Coord] -> Int
checkSquares [] = 0
checkSquares (x:xs) =
    let otherXes = filter (\y -> sameY y x) xs
    in (length $ filter (\o -> isSquare x o xs) otherXes) + checkSquares xs

isSquare :: Coord -> Coord -> [Coord] -> Bool
isSquare _ _ [] = False
isSquare f s rest =
    let diff = getX s - getX f
    in any (\z -> sameX z f && getY z == (getY f + diff)) rest && 
        any (\z -> sameX z s && getY z == (getY s + diff)) rest

makeMap :: [String] -> Int -> [Coord]
makeMap [] _ = []
makeMap (currentLine:moreLines) y = 
    let zipped = zip currentLine [0..] 
        trees = filter (\x -> fst x == '#') zipped 
    in (map (\x -> Coord (snd x) y) trees) ++
        makeMap moreLines (y + 1)

split :: String -> Char -> [String]
split "" _ = []
split xs c = let (ys, zs) = break (== c) xs
             in if null zs then [ys] else ys : split (drop 1 zs) c

data Coord = Coord { x::Int, y::Int } deriving (Show,Eq,Ord)
getX :: Coord -> Int
getX (Coord x _) = x

getY :: Coord -> Int
getY (Coord _ y) = y

sameX :: Coord -> Coord -> Bool
sameX i j = getX i == getX j

sameY :: Coord -> Coord -> Bool
sameY i j = getY i == getY j

delta :: Coord -> Coord -> Coord
delta x y = Coord (getX y - getX x) (getY y - getY x)

shiftClockwise :: Coord -> Coord
shiftClockwise c
    | getX c > 0 && getY c > 0 = Coord (negate (getX c)) (getY c)
    | getX c < 0 && getY c < 0 = Coord (negate (getX c)) (getY c)
    | getX c < 0 && getY c > 0 = Coord (getX c) (negate (getY c))
    | getX c > 0 && getY c < 0 = Coord (getX c) (negate (getY c))
    | otherwise = Coord 999999999 999999999

shiftCounterClockwise :: Coord -> Coord
shiftCounterClockwise c
    | getX c < 0 && getY c > 0 = Coord (negate (getX c)) (getY c)
    | getX c > 0 && getY c > 0 = Coord (getX c) (negate (getY c))
    | getX c > 0 && getY c < 0 = Coord (negate (getX c)) (getY c)
    | getX c < 0 && getY c < 0 = Coord (getX c) (negate (getY c))
    | otherwise = Coord 999999999 999999999


combine :: Coord -> Coord -> Coord
combine i j = Coord (getX i + getX j) (getY i + getY j) 

abs' :: Coord -> Coord
abs' x = Coord (abs $ getX x) (abs $ getY x)
