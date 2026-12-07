import GHC.Bits (Bits(isSigned))
import Data.List ((!?), elemIndex, scanl)
import GHC.Exts.Heap.Closures (GenStackFrame(nextChunk))
import Language.Haskell.TH (safe)
import Data.Bool (bool)
import System.OsString.Data.ByteString.Short.Word16 (numWord16)
main :: IO ()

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

checkSquareDist :: [String] -> Int -> Int -> Int -> Int -> Bool
checkSquareDist s n m d1 d2 = (isHash s n m) 
                        && (isHash s (n+d2) (m+d1)) 
                        && (isHash s (n+d1) (m-d2))
                        && (isHash s (n+d1+d2) (m+d1-d2))
                    
numSquares :: [String] -> Int
numSquares s = length [(n,m,d1,d2) | 
                        n <- [0..(width s)],
                        m <- [0..(height s)],
                        d1 <- [1..((height s) - m)],
                        d2 <- [0..((width s) - n - d1)],
                        checkSquareDist s n m d1 d2]

main = do
    contents <- readFile "day3/day3-input.txt"
    print $ numSquares $ lines $ contents
