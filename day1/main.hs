import Data.Char (isSpace)
import Data.List (dropWhileEnd, nub, sortOn)

main :: IO ()
main = do
  input <- readFile "input"
  let nums = read <$> (lines . dropWhileEnd isSpace) input :: [Int]
  let count num = foldl (\acc other -> acc + if num == other then 1 else 0) 0 nums
  let counts = (\num -> (count num, num)) <$> nums
  let sortedCounts = snd <$> (sortOn (negate . fst) . nub) counts
  let top3 = take 3 $ sortedCounts
  let bottom3 = (reverse . take 3 . reverse) $ sortedCounts
  print (foldl1 (*) top3, foldl1 (*) bottom3)
