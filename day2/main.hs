import Data.Char (isSpace)
import Data.List (dropWhileEnd)

decode :: Char -> Int
decode c = case c of
  'r' -> 0
  'o' -> 1
  'y' -> 2
  'g' -> 3
  'b' -> 4
  'v' -> 5

wrap :: Int -> Int
wrap i = case i `mod` 6 of
  0 -> 6
  other -> other

run :: String -> Int
run program = foldl advance 0 program
  where
    advance pos inst = pos + step
      where
        step = wrap $ targetModulo - posModulo
        posModulo = pos `mod` 6
        targetModulo = decode inst

main :: IO ()
main = do
  input <- readFile "input"
  let program = dropWhileEnd isSpace input
  print $ run program
