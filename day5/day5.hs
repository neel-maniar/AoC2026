import GHC.Base (divInt, divModInt)
import Data.List (nub, sort)

catNum :: Int -> Int -> Int
catNum new curr = curr * 10 + new

divNum :: Int -> Int -> Int
divNum divisor curr = curr `divInt` divisor

replace :: Eq a => a -> a -> [a] -> [a]
replace before after [] = []
replace before after (x:xs)
    | x == before   = after : (replace before after xs)
    | otherwise     = x : (replace before after xs)

replaceNum :: Char -> Char -> Int -> Int
replaceNum a b curr = read (replace a b (show curr))

toOctal :: Int -> Int
toOctal x
    | q == 0    = r
    | otherwise = catNum r (toOctal q)
    where
        (q,r) = x `divModInt` 8

backspace :: Int -> Int
backspace curr = curr `divInt` 10

slice :: Int -> Int -> String -> String
slice a b s
    | b < 0     = drop a $ take ((length s) + b) s
    | otherwise = drop a $ take b s


deduceAction :: String -> (Int -> Int)
deduceAction "[bksp]" = backspace
deduceAction "[oct]" = toOctal
deduceAction x
    | x !! 1 == '/' = divNum $ read $ slice 2 (-1) x
    | x !! 1 == '*' = (*) $ read $ slice 2 (-1) x
    | x !! 2 == '-' = replaceNum (x!!1) (x!!4)
    | otherwise     = catNum $ read $ slice 1 2 x   

applyToOne :: (Int -> Int) -> Int
applyToOne p = p 1

reachableOneStep :: [Int] -> [Int->Int] -> [Int]
reachableOneStep nums actionList = nub [action num | action <- actionList, num <- nums]

reachableNStep :: Int -> [Int->Int] -> [Int]
reachableNStep 0 _ = [0]
reachableNStep n actionList = reachableOneStep (reachableNStep (n-1) actionList) actionList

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
    let reachableNums = sort $ reachableNStep 3 (map deduceAction input)
    print $ reachableNums
    print $ sum $ reachableNums
    