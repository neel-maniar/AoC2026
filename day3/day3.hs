import GHC.Bits (Bits(isSigned))
main :: IO ()

-- For each #, check to the right. If you see a # k spaces 
-- to the right, then check k spaces down. If there is a #
-- there, then check k spaces diagonally down/right. If
-- there is a # there as well then add it to a running sum.

-- solve :: [String] -> Int
-- solve [] = 0
-- solve (x:xs) = 

isSquare :: Int -> Int -> [String] -> Bool
isSquare _ _ [] = False
isSquare m n xs = (xs!!m)!!n == '#'

main = do
    contents <- readFile "day3/test-input-1.txt"
    let
        inp = lines $ contents
    print $ isSquare 0 0 inp