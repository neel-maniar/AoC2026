import Data.Data (Data)
data Opening = Forbiddn | Required | DontKnow
  deriving (Show)

type DataTable = [(Char,(Opening,Opening,Opening,Opening),Int)]

dataTable :: DataTable
dataTable = [ ('|',(Required,Forbiddn,Required,Forbiddn),2)
            , ('-',(Forbiddn,Required,Forbiddn,Required),3)
            , ('F',(Forbiddn,Required,Required,Forbiddn),5)
            , ('7',(Forbiddn,Forbiddn,Required,Required),7)
            , ('L',(Required,Required,Forbiddn,Forbiddn),11)
            , ('J',(Required,Forbiddn,Forbiddn,Required),13)
            , ('#',(Forbiddn,Forbiddn,Forbiddn,Forbiddn),0)
            , ('.',(DontKnow,DontKnow,DontKnow,DontKnow),0)
            ]

scoreChar :: DataTable -> Char -> Int
scoreChar [] _ = 0
scoreChar (x:xs) char
  | char == key = s
  | otherwise   = scoreChar xs char
  where
    (key,_,s) = x
  
score :: DataTable -> [String] -> Int
score dataTable s = sum [
                        (scoreChar dataTable x) * (1 + rowNum + colNum * 1000) 
                        | (row, rowNum) <- zip s [0..]
                        , (x, colNum) <- zip row [0..]
                        ]

main :: IO ()
main = do
  -- content <- readFile "day9/day9-input.txt"
  content <- readFile "day9/test-input-1.txt"
  print $ lines content
  print $ dataTable
  print $ scoreChar dataTable '.'
  print $ score dataTable $ lines content