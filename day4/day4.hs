takeEvery :: Int -> [a] -> [a]
takeEvery _ [] = []
takeEvery n (x:xs) = x : (takeEvery n $ drop (n-1) xs)

dropQuestion :: String -> String
dropQuestion s = filter (/='?') s

isSame :: Eq a => [a] -> Bool
isSame [] = True
isSame (x:xs) = and (map (==x) xs)

isPeriodic :: Int -> String -> Bool
isPeriodic n s = and [(isSame.dropQuestion) $ takeEvery n $ drop i s | i<-[0..n]]

firstTrue :: (a -> Bool) -> [a] -> Maybe a
firstTrue _ [] = Nothing 
firstTrue p (x:xs)
    | p x       = Just x
    | otherwise = firstTrue p xs

minPeriod :: String -> Int
minPeriod s = case firstTrue (flip isPeriodic s) [1..] of 
    Nothing -> -1
    Just y  -> y

solve :: [String] -> Int
solve strings = sum [minPeriod s | s <- strings]

join :: [String] -> String
join = foldr (++) ""

main :: IO ()
main = do
    contents <- readFile "day4/day4-input.txt"
    -- contents <- readFile "day4/test-input-2.txt"
    print $ lines $ contents
    print $ isPeriodic 3 "rgbrgbrgbr" -- True
    print $ isPeriodic 6 "rgbrgbrgbr" -- True
    print $ minPeriod "rgbrgbrgbr" -- True
    let input = lines $ contents
    print $ solve input -- 4a
    print $ minPeriod $ join $ input -- 4b
    -- print $ minPeriod $ unlines $ input -- 4b
    