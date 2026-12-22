import Data.List (nub)

type Vertex = Int
type Edge = (Vertex,Vertex)
type Graph = [(Vertex,[Vertex])]

updateUniqueList :: Eq a => a -> [a] -> [a]
updateUniqueList x xs 
  | x `elem` xs = xs
  | otherwise   = x:xs

addDirectionalEdge :: Edge -> Graph -> Graph
addDirectionalEdge (x,y) [] = [(x,[y])]
addDirectionalEdge (x,y) ((key,vals):graph)
  | x==key    = (key, (updateUniqueList y vals)):graph
  | otherwise = (key,vals):addDirectionalEdge (x,y) graph

addEdge :: Edge -> Graph -> Graph
addEdge (x,y) = (addDirectionalEdge (y,x) . addDirectionalEdge (x,y))

splitOnSymbol :: Char -> String -> [String]
splitOnSymbol symbol xs = words $ map replaceWithSpace xs
  where
    replaceWithSpace x
      | x==symbol = ' '
      | otherwise = x

parseString :: String -> [Edge]
parseString s = [(read x, read y) | y <- splitOnSymbol ',' ys]
  where
    [x,ys] = splitOnSymbol '-' s

parseFullString :: String -> [Edge]
parseFullString = concat . (map parseString) . lines

constructGraph :: String -> Graph
constructGraph = foldr addEdge [] . parseFullString

identifyCorner :: Graph -> [Vertex]
identifyCorner = map fst . filter ((==2) . length . snd)

deleteVertex :: Vertex -> Graph -> Graph
deleteVertex v = filter ((/= v) . fst)

deleteVertices :: [Vertex] -> Graph -> Graph
deleteVertices vs g = foldr deleteVertex g vs

neighboursOf :: Vertex -> Graph -> [Vertex]
neighboursOf v g = case lookup v g of
    Just x  -> x
    Nothing -> []

neighboursOfVs :: [Vertex] -> Graph -> [Vertex]
neighboursOfVs vs g = nub $ concat $ map (`neighboursOf` g) vs
  
update :: [Vertex] -> Graph -> Graph
update _ [] = []
update _ [x] = [x]
update vs g = update (neighboursOfVs vs g) (deleteVertices vs g)


{-
We need to triangulate the coordinates.

We will find out the distance to each of 1,2,3 and then need to solve a system of equations.

|x-x1| + |y-y1| = a
|x-x2| + |y-y2| = b
|x-x3| + |y-y3| = c

s1 * (x-x1) + s2 * (y-y1) = a (1)
s3 * (x-x2) + s4 * (y-y2) = b (2)
s5 * (x-x3) + s6 * (y-y3) = c (3)

There are 2^6 different possibilities for the signs, s_i

We will know the signs from consistency requirements.

Never mind these equations are too long, I will use desmos xD
-}

manhattanDistance :: [Vertex] -> Vertex -> Graph -> Int
manhattanDistance vs goal g
  | goal `elem` vs = 0
  | otherwise      = 1 + manhattanDistance (neighboursOfVs vs g) goal g

manhattanDistanceMany :: [Vertex] -> [Vertex] -> Graph -> [[Int]]
manhattanDistanceMany xs ys g = [[manhattanDistance [x] y g | x <- xs] | y <- ys]

main :: IO ()
main = do
    contents <- readFile "day6/day6-input.txt"
    -- contents <- readFile "day6/test-input-1.txt"
    let g = constructGraph contents
    let corners = identifyCorner g
    print $ corners
    -- print $ update corners g

    -- Distance to goal from [1,2,3] (our "beacons")
    print $ manhattanDistanceMany [1,2,3] [2026] g -- 21, 26, 25. This is not enough to determine the exact location but we know that it's on y=x+4

    -- Distance of beacons to centre
    print $ manhattanDistanceMany [1,2,3] [849] g -- Again, all we know is that it lies on y=x+6

    -- Distance to corners from eachother
    print $ manhattanDistanceMany [1222,494,272] [146] g -- 40,40,80, implying that 146 and 272 are opposite eachother

    -- Distance of beacons from corners
    print $ manhattanDistanceMany [146,1222,494,272] [2] g -- 16,38,42,64, implying that 146 is top left, 272 is bottom right
    print $ manhattanDistanceMany [1222,494] [3,1] g -- 3 is closer than 1 to 1222, so 1222 is top right.
    print $ manhattanDistanceMany [1222] [1,2,3] g -- 1222 lies on the line y=126-x. But it must be directly NE from the centre, so 1222 is at (60,66)

    -- This gives us another beacon, 1222. This is enough to triangulate the position of 2026!!
    print $ manhattanDistanceMany [1,2,3,1222] [2026] g -- This yields a cross at (35,39)


    -- Distance from beacons to corners
    -- print $ manhattanDistanceMany [146,1222,494,272] [1,2,3] g
    -- print $ manhattanDistance [1222] 2 g
    -- print $ manhattanDistance [146] 2 g
    -- print $ manhattanDistance [494] 2 g
    -- print $ manhattanDistance [272] 2 g

    -- print $ manhattanDistance [1222] 2 g
    -- print $ manhattanDistance [146] 2 g
    -- print $ manhattanDistance [494] 2 g
    -- print $ manhattanDistance [272] 2 g

    -- print $ manhattanDistance [1222] 3 g
    -- print $ manhattanDistance [146] 3 g
    -- print $ manhattanDistance [494] 3 g
    -- print $ manhattanDistance [272] 3 g

    print $ manhattanDistance [1222] 2026 g
    -- print $ manhattanDistance [146] 2026 g
    -- print $ manhattanDistance [494] 2026 g
    -- print $ manhattanDistance [272] 2026 g

    -- print $ manhattanDistance [146] 1222 g
    -- print $ manhattanDistance [146] 494 g
    -- print $ manhattanDistance [146] 272 g