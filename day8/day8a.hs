import Language.Haskell.TH (safe)
import Control.Monad.RWS (MonadWriter(pass))
{-
Step 1:
abcde
^    v
abcdea

Step 2:
abcdea
 ^^   vv
abcdeacb

Step 3:
abcdeacb
  ^^^   vvv
abcdeacbedc

Step 4:
abcdeacbedc
   ^^^^    vvvv
abcdeacbedccaed

Step 5:
abcdeacbedccaed
    ^^^^^      vvvvv
abcdeacbedccaedebcae
-}

extendOnce :: Int -> String -> String
extendOnce n [] = error "String is empty"
extendOnce n s
  | length s < 2 * n - 1 = error "String is too short"
  | otherwise = s ++ (reverse . take n . drop (n-1)) s

extend :: Int -> Int -> String -> String
extend n _ [] = error "String is empty"
extend n m s
  | length s > n = s
  | otherwise = extend n (m+1) $ extendOnce m s

password :: Int -> Int -> String -> String
password start length seed = take length $ drop (start-1) $ extend (start+length) 1 seed

main :: IO ()
main = do
  print $ extendOnce 2 "abcdea"
  print $ extend 60 1 "abcde"
  print $ password 60 8 "abcde"
  print $ password 1405 16 "mjncshkq"

