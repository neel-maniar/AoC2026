extendOnce :: Int -> String -> String
extendOnce n [] = error "String is empty"
extendOnce n s
  | length s < n = error "String is too short"
  | otherwise = drop 1 s ++ (reverse . take n) s

extend :: Int -> Int -> String -> (String, Int)
extend n _ [] = error "String is empty"
extend n count s
  | length s > n = (s,count)
  | otherwise = extend (n-1) (count+1) $ extendOnce count s

password :: Int -> Int -> String -> String
password start length seed = take length $ drop (start-count) $ extended
  where
    (extended, count) = extend (start+length) 1 seed

index :: (a->Bool) -> [a] -> Int
index p (x:xs)
  | p x = 0
  | otherwise = 1 + (index p xs)

triangularNumber :: Int -> Int
triangularNumber n = (n * (n+1)) `div` 2

triangularNumberList :: [Int]
triangularNumberList = [triangularNumber n | n<-[1..]]
  
whichBlock :: Int -> Int
whichBlock n = index (>=n) triangularNumberList

mapping :: Int -> Int -> Int
mapping l n = block + distance
  where
    t = n - l + 1
    block = whichBlock t
    upperBoundary = triangularNumber (block + 1)
    distance = upperBoundary - t
  
mapUntilSeed :: Int -> Int -> Int
mapUntilSeed l n
  | n < l = n
  | otherwise = mapUntilSeed l $ mapping l n

solve :: String -> Int -> Int -> String
solve seed start l = map ((!!) seed) $ map (mapUntilSeed (length seed)) [start-1..start+l-2]

main :: IO ()
main = do
  let bigNum = 100000000000000

  let seed = "abcde"
  let start = 60 + bigNum
  let l = 8
  print $ map ((!!) seed) $ map (mapUntilSeed (length seed)) [start-1..start+l-2]
  print $ solve seed start l

  let seed = "mjncshkq"
  let start = 1405 + bigNum
  let l = 16
  print $ solve seed start l
-- abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc
-- abcdeacbedccaedebcaecd