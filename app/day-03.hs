import Util (aoc)
import Debug.Trace
import Data.Functor ((<&>))
import Data.Set (Set)
import qualified Data.Set as Set

part1 :: String -> Int
part1 input = squares
  where
    grid = lines input
    rows = length grid
    treeCoords :: [(Int, Int)]
    treeCoords =
      zip [0..] grid >>= \(y, row) ->
        zip [0..] row >>= \(x, c) -> if c == '#' then [(y, x)] else []
    trees :: Set (Int, Int)
    trees = Set.fromList treeCoords
    squares = sum $ map countSquaresFromTopLeft treeCoords
    countSquaresFromTopLeft (y, x) = sum $
      [1..rows-y-1] <&> \w ->
        if Set.isSubsetOf (otherCorners y x w) trees
          then 1
          else 0
    otherCorners :: Int -> Int -> Int -> Set (Int, Int)
    otherCorners y x w = Set.fromList [(y+w, x), (y+w, x+w), (y, x+w)]

part2 :: String -> Int
part2 input = 0

main :: IO ()
main = aoc part1 part2
