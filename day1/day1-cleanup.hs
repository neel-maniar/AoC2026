import Data.List (sortOn, sort, group)

makeFreqTable :: Ord a => [a] -> [(a, Int)]
makeFreqTable =
    map (\g -> (head g, length g)) . group . sort

sParse :: String -> [Int]
sParse = map read . lines

main :: IO ()
main = do
    contents <- readFile "day1/day1-input.txt"

    let freqs = sortOn snd $ makeFreqTable $ sParse contents

    print $ product $ map fst $ take 3 $ reverse freqs
    print $ product $ map fst $ take 3 freqs