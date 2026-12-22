import Data.List (nub, sort)
import Text.XHtml (action)

catNum :: Int -> Int -> Int
catNum new curr = curr * 10 + new

replace :: Eq a => a -> a -> [a] -> [a]
replace before after = map (\x -> if x==before then after else x)

replaceNum :: Char -> Char -> Int -> Int
replaceNum a b curr = read (replace a b (show curr))

toOctal :: Int -> Int
toOctal x
    | q == 0    = r
    | otherwise = catNum r (toOctal q)
    where
        (q,r) = x `divMod` 8

slice :: Int -> Int -> String -> String
slice a b s
    | b < 0     = drop a $ take ((length s) + b) s
    | otherwise = drop a $ take b s


deduceAction :: String -> (Int -> Int)
deduceAction "[bksp]" = (`div` 10)
deduceAction "[oct]" = toOctal
deduceAction ('[':'/':xs) = (`div` (read $ init $ xs)) -- E.g. [/xs]
deduceAction ('[':'*':xs) = ((*) (read $ init $ xs)) -- E.g. [*xs]
deduceAction ['[',x,'-','>',y,']'] = replaceNum x y
deduceAction x = catNum $ read $ slice 1 2 x

applyToOne :: (Int -> Int) -> Int
applyToOne p = p 1

reachableOneStep :: [Int] -> [Int->Int] -> [Int]
reachableOneStep nums actionList = nub [action num | action <- actionList, num <- nums, (action num) < 10000]

reachableNStep :: Int -> [Int->Int] -> [Int]
reachableNStep 0 _ = [0]
reachableNStep n actionList = reachableOneStep (reachableNStep (n-1) actionList) actionList

-- keep calling reachableOneStep until the length of [Int] doesn't increase
reachable :: Int -> [Int] -> [Int->Int] -> [Int]
reachable len nums actionList
    | sizeOfNextReachable > len = reachable sizeOfNextReachable nextReachable actionList
    | otherwise                 = nums
    where 
        nextReachable = reachableOneStep nums actionList
        sizeOfNextReachable = length $ nextReachable

main :: IO ()
main = do
    contents <- readFile "day5/day5-input.txt"
    -- contents <- readFile "day5/test-input-1.txt"
    let input = words $ contents
    print $ input
    print $ replaceNum '3' '4' 303
    print $ toOctal 173
    print $ "[1->9]"!!1
    print $ "[1->9]"!!4
    -- let x = "[/3]"
    -- print $ slice 2 (-1) x

    print $ map (applyToOne . deduceAction) $ words $ contents
    let actionList = map deduceAction input
    let reachableNums = sort $ reachableNStep 3 actionList
    print $ reachableNums
    print $ sum $ reachableNums -- 26346
    -- print $ sort $ reachableNStep 4 actionList
    -- print $ length $ reachableNStep 1 actionList
    -- print $ length $ reachableNStep 2 actionList
    -- print $ length $ reachableNStep 3 actionList
    -- print $ length $ reachableNStep 4 actionList
    -- print $ length $ reachableNStep 5 actionList
    -- print $ length $ reachableNStep 6 actionList
    -- print $ length $ reachableNStep 7 actionList
    -- print $ length $ reachableNStep 8 actionList
    -- print $ length $ reachableNStep 9 actionList
    -- print $ length $ reachableNStep 10 actionList
    -- print $ length $ reachableNStep 11 actionList
    -- print $ length $ reachableNStep 12 actionList
    -- print $ length $ reachableNStep 13 actionList
    let finalList = reachable 1 [0] actionList
    print $ sum $ finalList
    print $ length $ finalList
    