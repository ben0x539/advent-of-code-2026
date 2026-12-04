import Util (aoc)
import Data.List (sortOn)
import Debug.Trace

part1 :: String -> Int
part1 input = go False 0 program []
  where
    program = concat (lines input)
    go _ pos [] _  = pos
    go m pos xs [] = go m pos xs "roygbv"
    go m pos (x:xs) (p:ps)
      | x /= p    = go True  (pos+1) (x:xs) ps
      | m         = go False pos     xs     (p:ps)
      | otherwise = go False (pos+6) xs     (p:ps)


part2 :: String -> Int
part2 input = part1 $ traceId shuffled
  where
    shuffled = sortOn dec input
    dec :: Char -> Int
    dec 'r' = 0
    dec 'o' = 5
    dec 'y' = 4
    dec 'g' = 3
    dec 'b' = 2
    dec 'v' = 1
    dec _   = 42

main :: IO ()
main = aoc part1 part2
