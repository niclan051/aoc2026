import Data.Char (isSpace)
import Data.List (dropWhileEnd, sortOn)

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

advance :: Int -> Int -> Int
advance pos target = pos + step pos target

step :: Int -> Int -> Int
step pos target = wrap $ target - pos `mod` 6

run :: [Int] -> Int
run insts = foldl advance 0 insts

rearrange :: [Int] -> [Int]
rearrange insts = rearranged
  where
    rearranged = rearrangeStep 0 insts
    rearrangeStep pos [] = []
    rearrangeStep pos insts = first : rearrangeStep (advance pos first) rest
      where
        (first : rest) = sortOn (negate . step pos) insts

main :: IO ()
main = do
  input <- readFile "input"
  let insts = decode <$> (dropWhileEnd isSpace) input
  print $ (run insts, (run . rearrange) insts)
