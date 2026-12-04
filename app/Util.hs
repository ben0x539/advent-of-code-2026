{-# LANGUAGE FlexibleInstances, UndecidableInstances #-}

module Util (aoc) where

import System.Environment (getProgName)
import System.IO
import Control.Exception
import Text.Printf

aoc :: (Show a, Show b) => (String -> a) -> (String -> b) -> IO ()
aoc part1 part2 = aoc_ (return . part1) (return . part2)

aoc_ :: (Show a, Show b) => (String -> IO a) -> (String -> IO b) -> IO ()
aoc_ part1 part2 = do
  day <- getProgName
  sample <- readFile $ printf "data/%s-sample.txt" day
  input <- readFile $ printf "data/%s-input.txt" day
  hPutStrLn stderr "part 1 with sample:"
  tryPrint $ part1 sample
  hPutStrLn stderr "part 1 with input:"
  tryPrint $ part1 input
  hPutStrLn stderr "part 2 with sample:"
  tryPrint $ part2 sample
  hPutStrLn stderr "part 2 with input:"
  tryPrint $ part2 input

tryPrint :: Show a => IO a -> IO ()
tryPrint m = (m >>= print) `catch` complain
  where
    complain :: SomeException -> IO ()
    complain e = hPutStrLn stderr $ " -- error: " ++ show e
