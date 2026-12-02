module Year2026.Day2 (partOne, partTwo) where

import Control.Monad.Writer

import Data.List (delete)
import Data.Monoid (Sum (..))
import MeLude
import Util (dedup, maximumByKey)

waypoints :: String
waypoints = "roygbv"

onlyWaypoints :: String -> String
onlyWaypoints = filter (`elem` waypoints)

partOne :: String -> Either String String
partOne = do
  filter (`elem` waypoints)
    >>> foldM_ moveToDest (cycle waypoints)
    >>> execWriter
    >>> getSum
    >>> show
    >>> Right
 where
  moveToDest :: String -> Char -> Writer (Sum Int) String
  moveToDest waypoints dest = do
    let (before, rest) = span (/= dest) (drop 1 waypoints)
    tell $ 1 + fromIntegral (length before)
    pure rest

partTwo :: String -> Either String String
partTwo input = Right $ show $ go (onlyWaypoints input) (cycle waypoints)
 where
  go program waypoints = do
    let remainingOptions = map fst $ dedup program
    let distance waypoint = 1 + (length $ takeWhile (/= waypoint) (drop 1 waypoints))
    case maximumByKey distance remainingOptions of
      Nothing -> 0
      Just chosen -> do
        let stepTo chosen = dropWhile (/= chosen) . drop 1
        distance chosen + go (delete chosen program) (stepTo chosen waypoints)

