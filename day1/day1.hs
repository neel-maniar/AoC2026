import System.IO  
import Control.Monad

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

makeFreqTable :: [a] -> [(a, Int)] 

main = do
    print $ split "1\n2\n3\n4"
    print $ split "\n2\n3\n4"
    print $ split "2\n3\n4"
    print $ prepend '1' ["23","45","56","78"]
    print $ map strToInt ["23","45","56","78"]

-- split :: String -> String
-- split [] = []
-- split (x:xs)
--     | 


-- main = do
--     contents <- readFile "day1/day1-test-input.txt"
--     print contents
--     print $ split contents
