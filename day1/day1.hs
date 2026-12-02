import System.IO  
import Control.Monad
import Data.IntMap (update)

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


-- findMaxInFreqTable :: Eq a => [(a,Int)] -> (Maybe a,Int)
-- findMaxInFreqTable [] = (Nothing,-1)
-- findMaxInFreqTable (x:xs)


main = do
    print $ split "1\n2\n3\n4"
    print $ split "\n2\n3\n4"
    print $ split "2\n3\n4"
    print $ prepend '1' ["23","45","56","78"]
    print $ map strToInt ["23","45","56","78"]
    print $ updateFreqTable 3 [(1,2),(3,2),(3,4)]
    print $ makeFreqTable [1,2,3,4,4,5,5,5,5]

-- split :: String -> String
-- split [] = []
-- split (x:xs)
--     | 


-- main = do
--     contents <- readFile "day1/day1-test-input.txt"
--     print contents
--     print $ split contents
