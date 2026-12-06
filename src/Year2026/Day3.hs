module Year2026.Day3 (partOne, partTwo) where

import Control.Monad.Writer (execWriterT, lift, tell)
import Data.Pos (Pos (Pos))
import Data.Pos qualified as Pos
import Data.Set qualified as Set
import MeLude
import Util (dedup, trim, pairs)

type Trees = Set Pos

parse :: String -> Either String Trees
parse str = execWriterT do
  let rows = filter (not . null) . map (trim isSpace) $ lines str
  forM_ (zip [0 ..] rows) $ \(y, row) -> forM_ (zip [0 ..] row) $ \(x, c) -> do
    let pos = Pos x y
    case c of
      '#' -> tell $ Set.singleton pos
      '.' -> pure ()
      _ -> lift $ Left $ "cannot parse row: " <> row

type Rect = [Pos]

allSquares :: Trees -> [Rect]
allSquares trees = do
  p1 <- Set.toList trees
  p2 <- Set.toList trees
  guard $ p1 /= p2
  let diff = p2 - p1
  let rotate = \(Pos x y) -> Pos (-y) x
  let p3 = p2 + (rotate diff)
  let p4 = p3 - diff
  guard $ Set.member p3 trees
  guard $ Set.member p4 trees
  pure [p1, p2, p3, p4]


partOne :: String -> Either String String
partOne input = do
  let isSquare = all (\(p1, p2) -> p1.x == p2.x || p1.y == p2.y) . pairs

  show . length . map fst . dedup . map sort . filter isSquare . allSquares <$> parse input

partTwo :: String -> Either String String
partTwo input = do
  show . length . map fst . dedup . map sort .                   allSquares <$> parse input

