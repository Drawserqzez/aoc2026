{-# LANGUAGE ViewPatterns #-}
import Data.Map (Map, member, lookup, empty, union, insert, null, toList, singleton)
import Data.Char (isUpper)
import Data.List (isInfixOf, find, sortOn, isPrefixOf)
import Data.Maybe
import Text.Read (readMaybe)

main = do
    input <- readFile "./realinput.txt"
    -- let input = "A is at 10606,13707\n" ++
    --             "B is +17,-161 from A\n" ++
    --             "C is -91,+60 from D\n" ++
    --             "E is at 10379,13888\n" ++
    --             "G is +0,-0 from H\n" ++
    --             "SHOVEL is between F and C\n" ++
    --             "F is at 9960,13817\n" ++ 
    --             "D is between E and B"

    let lines = split input '\n'

    putStrLn $ show $ resultisise "SHOVEL" lines

    return ()

resultisise :: String -> [String] -> Coordinate
resultisise s l
    | length dependents == 0 = atKind' keyLine
    | length dependents == 1 = fromKind' keyLine (resultisise (head dependents) l)
    | otherwise = betwixt (resultisise (head dependents) l) (resultisise (last dependents) l)
    where keyLine     = findKeyLine s l
          dependents  = otherKeys keyLine

findKeyLine :: String -> [String] -> String
findKeyLine "" _ = ""
findKeyLine _ [] = ""
findKeyLine s l
    | isJust f = fromJust f
    | otherwise = ""
    where f = find (\x -> s == (head $ split x ' ')) l

otherKeys :: String -> [String]
otherKeys s 
    | length keys <= 1 = []
    | otherwise = tail keys
    where parts = map fromJust $ filter isJust $ map checkPart $ split s ' '
          keys  = map snd $ filter (\y -> fst y == KEY) parts

data Coordinate = Coordinate { x::Int, y::Int } deriving (Show, Eq, Ord)
data Part = KEY | COORD | PLACE | OTHER deriving (Eq, Show, Ord)

atKind' :: String -> Coordinate
atKind' x -- = fromJust $ toCoord $ fromJust $ lookup' COORD $ map fromJust $ filter isJust $ map checkPart $ split x ' '
    | isJust c = fromJust c
    | otherwise = Coordinate (-999) (-999)
    where c = toCoord $ fromJust $ lookup' COORD $ map fromJust $ filter isJust $ map checkPart $ split x ' '

fromKind' :: String -> Coordinate -> Coordinate
fromKind' s c = coordbine c $ atKind' s

checkPart :: String -> Maybe (Part, String)
checkPart x
    | all isUpper x = Just (KEY, x)
    | ',' `elem` x = Just (COORD, x)
    | otherwise = Nothing

coordbine :: Coordinate -> Coordinate -> Coordinate
coordbine (Coordinate ax ay) (Coordinate bx by) = Coordinate (ax + bx) (ay + by) 

betwixt :: Coordinate -> Coordinate -> Coordinate
betwixt (Coordinate ax ay) (Coordinate bx by)
    = let x = quot (ax - bx) 2
          y = quot (ay - by) 2
      in Coordinate (bx + x) (by + y)

-- toCoord' :: String -> Coordinate
-- toCoord' x
--     | length sp == 2 = Coordinate  
--     where sp = split x ' '
--           l  = map parse' $ map (\y -> filter (\z -> z /= '+') y) sp

toCoord :: String -> Maybe Coordinate
toCoord "" = Nothing
toCoord x
    | length sp > 2 = Nothing
    | length l == 2 = Just $ Coordinate { x = (head l), y = (last l) }
    | otherwise = Nothing
    where sp = split x ','
          l  = map fromJust $ filter isJust $ map parse' $ map (\y -> filter (\z -> z /= '+') y) sp

lookup' :: (Eq a) => a -> [(a, b)] -> Maybe b
lookup' k l = let f = find (\x -> (fst x) == k) l
    in if isJust f then
        Just $ snd $ fromJust f
    else
        Nothing

parse' :: String -> Maybe Int
parse' "" = Nothing
parse' t = readMaybe t
            
split :: String -> Char -> [String]
split "" _ = []
split xs c = let (ys, zs) = break (== c) xs
             in if Prelude.null zs then [ys] else ys : split (drop 1 zs) c

