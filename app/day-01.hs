import Util (aoc)
import Prelude hiding (head)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (group, head)

part1 :: String -> Int
part1 input = let
    numbers = map read . lines $ input
    groups = group . sort $ (numbers :: [Int])
    mostCommon = take 3 . map head $ sortOn (negate . length) groups
  in product mostCommon

part2 :: String -> Int
part2 input = let
    numbers = map read . lines $ input
    groups = group . sort $ (numbers :: [Int])
    mostCommon = take 3 . map head $ sortOn length groups
  in product mostCommon

main :: IO ()
main = aoc part1 part2
