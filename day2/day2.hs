import System.IO  
import Control.Monad

-- solve :: String -> Int
-- solve "" = 0
-- solve 'r':xs = 

-- updateDistance 'r' 0 -> 6
-- ((0 + 6 - 0)//6) * 6 + 0
-- updateDistance 'r' 1 -> 6
-- updateDistance 'r' 2 -> 6
-- updateDistance 'r' 6 -> 12

-- updateDistance 'o' 0 -> 1
-- ((0 + 6 - 1)//6) * 6 + 1
-- updateDistance 'o' 1 -> 7
-- (1 + 6 - 1)//6 * 6
-- updateDistance 'o' 2 -> 7
-- (2 + 6 - 1)//6 * 6
-- updateDistance 'o' 7 -> 13

-- updateDistance 'g' 0 -> 2
-- ((0 + 6 - 2)//6) * 6 + 2
-- updateDistance 'g' 2 -> 8
-- ((2 + 6 - 2)//6) * 6 + 2

rainbowOrder :: Char -> Int
rainbowOrder 'r' = 6
rainbowOrder 'o' = 1
rainbowOrder 'y' = 2
rainbowOrder 'g' = 3
rainbowOrder 'b' = 4
rainbowOrder 'v' = 5


updateDistance :: Char -> Int -> Int
updateDistance 'r' 

-- roygbv

main :: IO ()
main = do
    contents <- readFile "day2/day2-input.txt"
    print contents