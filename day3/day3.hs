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
    Just x -> case (x !? n) of
        Nothing -> False
        Just '#' -> True
        otherwise -> False

-- getSubGrid :: [String] -> Int -> Int -> [String]
-- getSubGrid [] _ _ = []
-- getSubGrid xs 



-- ["#..#",".....",".....",".#..#","....."]
-- for each element in width, check if the element to the right is a #
-- I want to know my position but only to the right, so 1. So then I
-- can check (0), (1), (2), then realise that (3) has a hash, so 
-- I check (1,3).
-- It's weird to me that I need to know my position rightways but not
-- downways.

-- I also have to keep going once I've found one hash to the right. It
-- doesn't end there. I feel like this is a very Pythonic way to write
-- Haskell but I'm not used to thinking about things in the Haskell way!
-- So I actually need a list of integers...

createIndexList :: Int -> [Int]
createIndexList n = scanl (+) 0 (replicate (n-1) 1)

createOneIndexList :: Int -> [Int]
createOneIndexList n = scanl (+) 1 (replicate (n) 1)

-- whereHashRightHelper :: String -> Int -> [Int]
-- whereHashRightHelper [] _ = []
-- whereHashRightHelper (c:cs) x
--     | c == '#'  = x:next
--     | otherwise = next
--     where
--         next = whereHashRightHelper cs (x+1)
    
-- whereHashRight :: String -> [Int]
-- whereHashRight x = whereHashRightHelper x 0


-- filterVerticals :: [String] -> Int -> [Int]
-- filterVerticals [] _ = []
-- filterVerticals s@(c:cs) x = filter (isHash s x) (whereHashRight c)

-- filterDiagonals :: [String] -> Int -> [Int]
-- filterDiagonals [] _ = []
-- filterDiagonals s@(c:cs) x = filter (isHash s x) (whereHashRight c)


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
        idxSet = createOneIndexList (w - n)
    

numSquaresInRow :: [String] -> Int
numSquaresInRow s = sum [numSquaresSpecific s n 0 | n <- idxSet]
    where
        idxSet = createIndexList $ width s

numSquares :: [String] -> Int
numSquares [] = 0
numSquares s@(x:xs) = (numSquaresInRow s) + numSquares xs

main = do
    contents <- readFile "day3/day3-input.txt"
    let
        inp = lines $ contents
    print inp
    print $ length Nothing
    -- print $ createIndexList $ 5
    -- print "whereHashRight"
    -- print $ (whereHashRight "#...#.#") == [0,4,6]
    -- print $ (whereHashRight "#..#") == [0,3]
    -- print "isHashFixedCol"
    -- print $ (isHash ["#..#",".....",".....",".#..#","....."] 1 1)
    -- print $ (isHash ["#..#",".....",".....",".#..#","....."] 1 3)
    -- print "filterVerticals"
    -- print $ (filterVerticals [".#..#",".....",".....",".#..#","....."] 1)
    -- print $ (filterVerticals [".#..#",".....",".....",".#..#","....."] 1) == [0,3]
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
        idxSet = createIndexList (width(s))
    print $ safeHead s
    print $ width s
    print $ length s
    print $ [numSquaresSpecific s n 0 | n <- idxSet]

    print "numSquares"
    print $ numSquares inp
