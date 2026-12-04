{-# LANGUAGE FlexibleInstances, UndecidableInstances #-}

module Util (aoc) where

import System.Environment
import System.Directory
import System.IO
import Control.Exception
import Text.Printf
import Control.Monad
import Data.List

aoc :: Show a => (String -> a) -> (String -> a) -> IO ()
aoc part1 part2 = aoc_ (return . part1) (return . part2)

aoc_ :: Show a => (String -> IO a) -> (String -> IO a) -> IO ()
aoc_ part1 part2 = do
  day <- getProgName
  args <- getArgs
  if null args
    then do
      input <- readFile $ printf "data/%s-input.txt" day
      samples <-
        sort . filter ((day ++ "-sample") `isPrefixOf`) <$> listDirectory "data"
      forM_ [(1 :: Int, part1), (2, part2)] $ \(n, p) -> do
        forM_ samples $ \file -> do
          sample <- readFile $ "data/" ++ file
          case lines sample of
            [line] -> hPrintf stderr "part %d with sample %s (%s):\n" n file line
            _      -> hPrintf stderr "part %d with sample %s:\n"      n file
          tryPrint $ p sample

        hPrintf stderr "part %d with input:\n" n
        tryPrint $ p input
        hPutStrLn stderr ""
    else forM_ args $ \file -> do
      input <- readFile file
      forM_ [(1 :: Int, part1), (2, part2)] $ \(n, p) -> do
        hPrintf stderr "part %d with %s:\n" n file
        tryPrint $ p input

tryPrint :: Show a => IO a -> IO ()
tryPrint m = (m >>= print >> hFlush stdout) `catch` complain
  where
    complain :: SomeException -> IO ()
    complain e = hPutStrLn stderr $ " -- error: " ++ show e
