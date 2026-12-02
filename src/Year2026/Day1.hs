module Year2026.Day1 (partOne, partTwo) where

import MeLude
import Util

parse :: String -> Either String [Int]
parse = traverse readInt . filter (not . null) . map trimSpace . lines

partOne :: String -> Either String String
partOne = do
  parse >>> (<$>) do
    dedup
      >>> sortBy (flip compare `on` snd)
      >>> take 3
      >>> map fst
      >>> foldl' (*) 1
      >>> show

partTwo :: String -> Either String String
partTwo input =
  parse input <&> do
    dedup
      >>> sortBy (compare `on` snd)
      >>> take 3
      >>> map fst
      >>> foldl' (*) 1
      >>> show
