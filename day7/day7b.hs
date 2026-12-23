type Vertex = String
type Coordinate = (Int, Int)
data Edge =   Translation (Vertex, Coordinate)
            | Between (Vertex, Vertex)
            | IsAt Coordinate
  deriving (Show)
type Graph = [(Vertex,Edge)]

add :: Coordinate -> Coordinate -> Coordinate
add (x,y) (a,b) = (x+a,y+b)

scalarDiv :: Coordinate -> Int -> Coordinate
scalarDiv (x,y) k = (x `div` k,y `div` k)

-- Want to reverse the translation stuff and find BBPB
parseLine :: String -> (Vertex, Edge)
parseLine s
      | length sList == 4 = (sList!!0, IsAt (parseCoordinate (sList!!3)))
      | length sList == 5 = (sList!!4, Translation (sList!!0,parseCoordinatePlusMinus (sList!!2)))
      | length sList == 6 = (sList!!0, Between (sList!!3,sList!!5))
      | otherwise = error "invalid line"
  where
    sList = words s
  
parse :: String -> Graph
parse s = map parseLine $ lines s
  
parseCoordinate :: String -> Coordinate
parseCoordinate s = (a,b)
  where
    (a',_:b') = break (==',') s
    (a,b) = (read a', read b')

parseCoordinatePlusMinus :: String -> Coordinate
parseCoordinatePlusMinus s = (a,b)
  where
    (a',_:b') = break (==',') s
    (signA:magnitudeA,signB:magnitudeB) = (a',b')
    (a,b) = (- sign signA * read magnitudeA, -sign signB * read magnitudeB)

sign :: Char -> Int
sign '+' = 1
sign '-' = -1

splitOnSymbol :: Char -> String -> [String]
splitOnSymbol symbol xs = words $ map replaceWithSpace xs
  where
    replaceWithSpace x
      | x==symbol = ' '
      | otherwise = x

getCoordinate :: Vertex -> Graph -> Coordinate
getCoordinate v g = case lookup v g of
  Just x -> case x of
    IsAt coordinate -> coordinate
    Between (vertex1,vertex2) -> (getCoordinate vertex1 g `add` getCoordinate vertex2 g) `scalarDiv` 2
    Translation (vertex, coordinate) -> getCoordinate vertex g `add` coordinate
  Nothing -> error ("vertex "++v++" not in graph")



main :: IO ()
main = do
  contents <- readFile "day7/day7-input.txt"
  let g = parse contents
  print $ getCoordinate "BBPB" g