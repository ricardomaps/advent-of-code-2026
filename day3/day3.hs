import Data.Array (Array, (!))
import qualified Data.Array as Array

type Grid = Array (Int, Int) Char

toGrid :: String -> Grid
toGrid s = Array.listArray ((0, 0), (x, y)) (concat rows)
  where
    rows = lines s
    x = length rows - 1
    y = length (head rows) - 1

solve1 :: Grid -> Int
solve1 g =
  length
    [ ()
    | ((x, y), '#') <- Array.assocs g,
      z <- [1 .. min x y],
      let corners = [(x - z, y), (x, y - z), (x - z, y - z)],
      all (\c -> g ! c == '#') corners
    ]

solve2 :: Grid -> Int
solve2 g = 
  length
    [ ()
    | ((x, y), '#') <- Array.assocs g,
      a <- [1..x],
      b <- [0..y-a],
      let corners = [(x - a, y - b), (x - a + b, y - a - b), (x + b, y - a)],
      all (\c -> inbound c && g ! c == '#') corners
    ]
  where
    (_, (m, n)) = Array.bounds g
    inbound (x, y) = x >= 0 && x <= m && y >= 0 && y <= n

main :: IO ()
main = do
  grid <- toGrid <$> readFile "input.txt"
  print $ solve1 grid
  print $ solve2 grid
