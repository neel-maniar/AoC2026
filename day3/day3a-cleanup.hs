import GHC.Bits (Bits(isSigned))
import Data.List ((!?), elemIndex, scanl)
import GHC.Exts.Heap.Closures (GenStackFrame(nextChunk))
import Language.Haskell.TH (safe)
import Data.Bool (bool)
import System.OsString.Data.ByteString.Short.Word16 (numWord16)
main :: IO ()

-- For each #, check to the right. If you see a # k spaces 
-- to the right, then check k spaces down. If there is a #
-- there, then check k spaces diagonally down/right. If
-- there is a # there as well then add it to a running sum.

-- solve :: [String] -> Int
-- solve [] = 0
-- solve (x:xs) = 

-- isHash takes the mth row and the nth column and checks if it's a hash or not
isHash :: [String] -> Int -> Int -> Bool
isHash [] _ _ = False
isHash xs n m = case (xs !? m) of
    Nothing -> False
    Just row -> (row !? n) == Just '#'

height :: [String] -> Int
height x = length x

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (x:xs) = Just x

width :: [String] -> Int
width xs = case safeHead xs of
    Just x -> length x
    Nothing -> 0

checkSquareDist :: [String] -> Int -> Int -> Int -> Bool
checkSquareDist s n m d = (isHash s n m) 
                        && (isHash s n (m+d)) 
                        && (isHash s (n+d) m)
                        && (isHash s (n+d) (m+d))
                    
boolToInt :: Bool -> Int
boolToInt True = 1
boolToInt False = 0

numSquaresSpecific :: [String] -> Int -> Int -> Int
numSquaresSpecific s n m = (sum $ map boolToInt [checkSquareDist s n m d | d <- idxSet])
    where 
        w = width s
        idxSet = [1..(w - n)]
    

numSquaresInRow :: [String] -> Int
numSquaresInRow s = sum [numSquaresSpecific s n 0 | n <- idxSet]
    where
        idxSet = [0..width s]

numSquares :: [String] -> Int
numSquares [] = 0
numSquares s@(x:xs) = (numSquaresInRow s) + numSquares xs

main = do
    contents <- readFile "day3/day3-input.txt"
    let
        inp = lines $ contents
    print inp
    print $ length Nothing
    print "isHash"
    print $ (isHash ["#"] 0 0)
    print $ (isHash ["##","##"] 0 0)
    print $ (isHash [".#..#",".....",".....",".#..#","....."] 1 0)
    print $ (isHash [".#..#",".....",".....",".#..#","....."] 4 0)
    print $ (isHash [".#..#",".....",".....",".#..#","....."] 1 3)
    print $ (isHash [".#..#",".....",".....",".#..#","....."] 4 3)

    print "checkSquareDist"
    print $ (checkSquareDist [".#..#",".....",".....",".#..#","....."] 1 1 3)

    print "numSquaresSpecific"
    print $ (numSquaresSpecific [".#..#",".....",".....",".#..#","....."] 1 0)

    print "numSquaresInRow"
    print $ numSquaresInRow [".#..#",".....",".....",".#..#","....."]

    let 
        s = [".#..#",".....",".....",".#..#","....."]
    print $ safeHead s
    print $ width s
    print $ length s
    print $ [numSquaresSpecific s n 0 | n <- [1..width s]]

    print "numSquares"
    print $ numSquares inp
