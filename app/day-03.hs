import Util (aoc)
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
        if all (`Set.member` trees) (otherCorners y x w)
          then 1
          else 0
    otherCorners :: Int -> Int -> Int -> [(Int, Int)]
    otherCorners y x w = [(y+w, x), (y+w, x+w), (y, x+w)]

part2 :: String -> Int
part2 input = squares
  where
    grid = lines input
    rows = length grid
    cols = case grid of r:_ -> length r ; _ -> 0
    treeCoords :: [(Int, Int)]
    treeCoords =
      zip [0..] grid >>= \(y, row) ->
        zip [0..] row >>= \(x, c) -> if c == '#' then [(y, x)] else []
    trees :: Set (Int, Int)
    trees = Set.fromList treeCoords
    squares = sum $ map countSquaresFromTopLeft treeCoords
    countSquaresFromTopLeft (y, x) = sum $
      [0..rows-y] >>= \dy -> [1..cols-x] >>= \dx ->
        if all (`Set.member` trees) (otherCorners y x dy dx)
          then [1]
          else []
    otherCorners :: Int -> Int -> Int -> Int -> [ (Int, Int)]
    otherCorners y x dy dx =
      [
        (y+dy,    x+dx      ),
        (y+dy+dx, x+dx-dy   ),
        (y   +dx,    x   -dy)
      ]

main :: IO ()
main = aoc part1 part2
