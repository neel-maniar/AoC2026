import System.IO  
import Control.Monad
import Data.IntMap (update)
import Data.List (sortOn, take)

-- split on '\n' character
split :: String -> [String]
split "" = []
split (x:[]) = [[x]]
split (x:xs)
    | x == '\n' = "":(split xs)
    | otherwise = prepend x (split xs)

-- helper for split function
prepend :: Char -> [String] -> [String]
prepend _ [] = []
prepend x (y:ys) = (x:y):ys

strToInt :: String -> Int
strToInt x = read x :: Int

makeFreqTable :: Eq a => [a] -> [(a, Int)] 
makeFreqTable [] = []
makeFreqTable (x:xs) = updateFreqTable x (makeFreqTable xs)

updateFreqTable :: Eq a => a -> [(a,Int)] -> [(a,Int)]
updateFreqTable key [] = [(key,1)]
updateFreqTable key ((x,y):xys)
    | key == x = ((x,y+1):xys)
    | otherwise = ((x,y):(updateFreqTable key xys))

sortFreqTable :: [(a,Int)] -> [(a,Int)]
sortFreqTable = sortOn snd

sParse :: String -> [Int]
sParse = map strToInt . split 

main = do
    contents <- readFile "day1/day1-input.txt"
    print contents
    print $ product $ map fst $ take 3 $ reverse $ sortFreqTable $ makeFreqTable $ sParse contents
    print $ product $ map fst $ take 3 $ sortFreqTable $ makeFreqTable $ sParse contents