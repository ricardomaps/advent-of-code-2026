import qualified Data.IntMap.Strict as IM
import Data.List (sortOn, product)

main :: IO ()
main = do
  input <- map read . lines <$> readFile "input.txt"
  let frequencies = IM.fromListWith (+) . map (, 1) $ input
      sortedIds = map fst . sortOn snd . IM.toList $ frequencies
      res1 = product . take 3 . reverse $ sortedIds
      res2 = product . take 3 $ sortedIds
  print res1
  print res2
 
