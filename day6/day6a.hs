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

main :: IO ()
main = do
    contents <- readFile "day6/day6-input.txt"
    -- contents <- readFile "day6/test-input-1.txt"
    print $ contents
    print $ updateUniqueList 5 [5,6]
    print $ updateUniqueList 5 [6]
    print $ updateUniqueList 5 []
    print $ map parseString $ lines contents
    print $ parseFullString contents
    print $ constructGraph contents
    let g = constructGraph contents
    print $ update (identifyCorner g) g