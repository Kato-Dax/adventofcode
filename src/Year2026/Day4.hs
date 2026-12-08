module Year2026.Day4 (partOne, partTwo) where

import Data.Function (fix)
import Data.Sequence ((!?))
import Data.Sequence qualified as Seq
import MeLude
import Util (trim)

findInstructions :: String -> String
findInstructions code = ($ 1) $ fix $ \next seqLen -> fromMaybe (next (seqLen + 1)) $ findWithSeqLen seqLen
 where
  findWithSeqLen :: Int -> Maybe String
  findWithSeqLen seqLen = do
    let seq = Seq.replicate seqLen '?'
    go 0 seq code
   where
    go i seq [] = Just $ toList seq
    go i seq ('?' : code) = go (i + 1) seq code
    go i seq (x : code)
      | c == Just x = do
          go (i + 1) seq code
      | c == Just '?' = do
          let updated = (Seq.update index x seq)
          go (i + 1) updated code
      | otherwise = Nothing
     where
      index = i `mod` seqLen
      c = seq !? index

partOne :: String -> Either String String
partOne =
  Right . show . sum . map (length . findInstructions) . filter (not . null) . map (trim isSpace) . lines

partTwo :: String -> Either String String
partTwo =
  Right . show . length . findInstructions . concat . filter (not . null) . map (trim isSpace) . lines
