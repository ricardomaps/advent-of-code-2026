import Data.List (elemIndex, sortOn)
import Data.Maybe (fromJust)

solve1 :: String -> Int
solve1 str = sum $ zipWith dist ('r':str) str
  where dist c n = let d = ind n - ind c in if d == 0 then 6 else d `mod` 6
        ind x    = fromJust $ elemIndex x "roygbv" 

solve2 :: String -> Int
solve2 = solve1 . sortOn ind
  where ind x = fromJust $ elemIndex x "rvbgyo"

main :: IO ()
main = do
  input <- init <$> readFile "input.txt"
  print $ solve1 input
  print $ solve2 input
