module Year2026.Day5 (partOne, partTwo) where

import Control.Monad.State.Strict qualified as State
import Data.Map qualified as Map
import Data.Set qualified as Set
import MeLude
import Util (readInt, trim)

type Digit = Int

data Instruction
  = Append Digit
  | Mul Digit
  | Div Digit
  | Replace Digit Digit
  | ToOctal
  | Backspace
  deriving (Show)

parse :: String -> Either String [Instruction]
parse input = do
  let instructions = words $ trim isSpace input
  traverse parseInstruction instructions

parseInstruction :: String -> Either String Instruction
parseInstruction ('[' : digit : ']' : []) | isDigit digit = Append <$> readInt [digit]
parseInstruction ('[' : '*' : digit : ']' : []) | isDigit digit = Mul <$> readInt [digit]
parseInstruction ('[' : '/' : digit : ']' : []) | isDigit digit = Div <$> readInt [digit]
parseInstruction ('[' : src : '-' : '>' : dst : ']' : []) | isDigit src && isDigit dst = Replace <$> readInt [src] <*> readInt [dst]
parseInstruction "[oct]" = Right ToOctal
parseInstruction "[bksp]" = Right Backspace
parseInstruction instr = Left $ "failed to parse instruction: " <> instr

toOctal :: Int -> Int
toOctal 0 = 0
toOctal n | n < 8 = n
toOctal n = toOctal (n `div` 8) * 10 + n `rem` 8

replace :: Int -> Int -> Int -> Int
replace src dst n | src == n = dst
replace src dst n | n < 10 = n
replace src dst n = replace src dst (n `div` 10) * 10 + replace src dst (n `mod` 10)

applyInstruction :: Instruction -> Int -> Int
applyInstruction instr n = case instr of
  Append digit -> n * 10 + digit
  Mul digit -> n * digit
  Div digit -> n `div` digit
  Replace src dst -> replace src dst n
  ToOctal -> toOctal n
  Backspace -> n `div` 10

solve :: Maybe Int -> [Instruction] -> Int
solve maxInstrs instructions = do
  let go :: Int -> Int -> State.State (Map Int (Set Int)) ()
      go depth n | n >= 10000 = pure ()
      go depth n | Just depth == maxInstrs = pure ()
      go depth n =
        State.gets (Map.lookup n) >>= \case
          Just cached -> pure ()
          Nothing -> do
            let nextNums = Set.fromList $ filter (< 10000) $ map (flip applyInstruction n) instructions
            State.modify' $ Map.insert n nextNums
            traverse_ (go (depth + 1)) nextNums

  sum $ Set.unions $ Map.elems $ State.execState (go 0 0) mempty

partOne :: String -> Either String String
partOne = fmap (show . solve (Just 3)) . parse

partTwo :: String -> Either String String
partTwo = fmap (show . solve Nothing) . parse
