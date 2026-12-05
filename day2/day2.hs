import System.IO  
import Control.Monad
import Data.List (sortOn, sort)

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
rainbowOrder 'r' = 0
rainbowOrder 'o' = 1
rainbowOrder 'y' = 2
rainbowOrder 'g' = 3
rainbowOrder 'b' = 4
rainbowOrder 'v' = 5

altrainbowOrder :: Char -> Int
altrainbowOrder 'r' = 6
altrainbowOrder x = rainbowOrder x

updateDistance :: Char -> Int -> Int
updateDistance c x = 
    let r = rainbowOrder c in
    ((x + 6 - r) `div` 6) * 6 + r

totalDistanceBackwards :: String -> Int
totalDistanceBackwards "" = 0
totalDistanceBackwards (c:cs) = updateDistance c (totalDistanceBackwards cs)

totalDistance :: String -> Int
totalDistance = totalDistanceBackwards . reverse

-- roygbv

-- [('r',4)] = 24
-- [('v',4)] = 23
-- [('b',4)] = 22
-- [('g',4)] = 21
-- [('y',4)] = 20
-- [('o',4)] = 19

-- [('r',4),('v',4)] = 24 + 23
-- [('r',1),('b',1)] = 6 + 4
-- [('r',1),('g',1)] = 6 + 3
-- [('r',1),('g',2)] = 6 + 9
-- freqTable = makeFreqTable "rybryb"
-- freqTable = makeFreqTable "rybryb"
-- [('r',2),('g',2)]
-- 4 * 6 - 0
-- 2 * 6 - 3
-- [('b',2)] = 10
-- 2 * 6 - (6-c)
-- (x-1) * 6 + c
-- roygbvroygbvroygbv

makeFreqTable :: Eq a => [a] -> [(a, Int)] 
makeFreqTable [] = []
makeFreqTable (x:xs) = updateFreqTable x (makeFreqTable xs)

updateFreqTable :: Eq a => a -> [(a,Int)] -> [(a,Int)]
updateFreqTable key [] = [(key,1)]
updateFreqTable key ((x,y):xys)
    | key == x = ((x,y+1):xys)
    | otherwise = ((x,y):(updateFreqTable key xys))


sortByRainbow :: [(Char, Int)] -> [(Char, Int)]
sortByRainbow x = reverse (sortOn (altrainbowOrder . fst) x)

furthestDistance :: [(Char, Int)] -> Int
furthestDistance [] = 0
furthestDistance ((c,x):xs) = (x-1) * 6 + (altrainbowOrder c) + furthestDistance xs

main :: IO ()
main = do
    contents <- readFile "day2/day2-input.txt"
    -- print $ updateDistance 'r' 0 -- 6
    -- print $ updateDistance 'r' 1 -- 6
    -- print $ updateDistance 'r' 6 -- 12
    -- print $ updateDistance 'o' 0 -- 1
    -- print $ updateDistance 'o' 1 -- 7
    -- print $ updateDistance 'o' 2 -- 7
    -- print $ updateDistance 'v' 0 -- 5
    -- print $ updateDistance 'v' 1 -- 5
    -- print $ updateDistance 'v' 5 -- 11
    -- print $ updateDistance 'v' 6 -- 11

    print $ totalDistance "r" -- 6
    print $ totalDistance "roygbv" -- 11
    print $ totalDistance "vbgyor" -- 30
    print $ totalDistance "vvvvvv" -- 35
    print $ totalDistance contents -- 35


    print $ makeFreqTable $ "royrrgbv"

    let 
        -- freqTable = makeFreqTable "rybryb"
        freqTable = makeFreqTable "yy"
        sortedTable = sortByRainbow freqTable
        dist = furthestDistance sortedTable

    print freqTable
    print sortedTable
    print dist

    print $ totalDistance $ reverse $ sortOn altrainbowOrder "rybryb" -- 32
    print $ totalDistance $ reverse $ sortOn altrainbowOrder "vrvbvg" -- 33 groovyyoyo
    print $ totalDistance $ reverse $ sortOn altrainbowOrder "groovyyoyo" -- 55
    print $ totalDistance $ reverse $ sortOn altrainbowOrder contents -- 55