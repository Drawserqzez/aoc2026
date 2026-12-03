import System.Environment
import Data.List
import Data.Maybe (isNothing)
import GHC.Internal.Data.Maybe

main = do
    input <- readFile "./realinput.txt"

    let splitLines = split input '\n' 

    let coords = makeMap splitLines 1

    let normal        = checkSquares coords
    let rotated       = boot coords
    --
    putStrLn $ show $ normal
    putStrLn $ show $ rotated 

boot :: [Coord] -> Int
boot [] = 0
boot (x:xs) =
    (root x xs) + boot xs

root :: Coord -> [Coord] -> Int
root _ [] = 0
root x (y:ys)
    | lx == Nothing || ly == Nothing = root x ys
    | any (\z -> z == fromJust lx) ys &&
        any (\z -> z == fromJust ly) ys = 1 + root x ys
    | otherwise = root x ys
    where d  = delta x y
          rd = rev d
          fdr = shiftClockwise rd
          lx = applyDelta x fdr
          ly = applyDelta y fdr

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
    let zipped = zip currentLine [1..] 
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

rev :: Coord -> Coord
rev c = Coord (getY c) $ getX c

shiftClockwise :: Coord -> Maybe Coord
shiftClockwise c
    | getX c > 0 && getY c > 0 = Just (Coord (negate (getX c)) (getY c))
    | getX c < 0 && getY c < 0 = Just (Coord (negate (getX c)) (getY c))
    | getX c < 0 && getY c > 0 = Just (Coord (getX c) (negate (getY c)))
    | getX c > 0 && getY c < 0 = Just (Coord (getX c) (negate (getY c)))
    | otherwise = Nothing

applyDelta :: Coord -> Maybe Coord -> Maybe Coord
applyDelta _ Nothing = Nothing
applyDelta c d
    | x <= 0 || y <= 0 = Nothing
    | otherwise = Just (Coord x y)
    where jd = fromJust d 
          x = (getX c + getX jd)
          y = (getY c + getY jd)

