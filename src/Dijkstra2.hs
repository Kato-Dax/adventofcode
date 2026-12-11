module Dijkstra2 (findEndNode, search) where

import Data.Heap (Heap)
import Data.Heap qualified as Heap
import Data.Map qualified as Map
import MeLude hiding (find)

type Cost = Int

data Tree node = Destination node | Branch node [WithCost (Tree node)]

searchSpace :: (node -> [(Cost, node)]) -> node -> (node -> Bool) -> Tree node
searchSpace edges start isTarget
  | isTarget start = Destination start
  | otherwise =
      Branch start [WithCost cost (searchSpace edges node isTarget) | (cost, node) <- edges start]

data WithCost a = WithCost Cost a
addCost :: Cost -> WithCost a -> WithCost a
addCost cost (WithCost c a) = WithCost (c + cost) a
instance Eq (WithCost a) where (==) = (==) `on` (\(WithCost cost _) -> cost)
instance Ord (WithCost a) where compare = compare `on` (\(WithCost cost _) -> cost)

search :: (Ord node) => (node -> [(Cost, node)]) -> node -> (node -> Bool) -> Maybe Cost
search edges start isTarget =
  case findEndNode edges start isTarget of
    (Nothing, _) -> Nothing
    (Just node, costs) -> Map.lookup node costs

findEndNode :: forall node. (Ord node) => (node -> [(Cost, node)]) -> node -> (node -> Bool) -> (Maybe node, Map node Cost)
findEndNode edges start isEnd =
  go
    (Heap.singleton (WithCost 0 (searchSpace edges start isEnd)))
    mempty
 where
  updateCost :: node -> Cost -> Map node Cost -> Map node Cost
  updateCost node cost = Map.alter (Just . min cost . fromMaybe cost) node

  go :: Heap (WithCost (Tree node)) -> Map node Cost -> (Maybe node, Map node Cost)
  go queue costs = do
    case Heap.viewMin queue of
      Nothing -> (Nothing, costs)
      Just (WithCost cost bestNode, queue) ->
        case bestNode of
          Destination node -> (Just node, updateCost node cost costs)
          Branch node@(flip Map.lookup costs -> Just _) next ->
            go queue costs
          Branch node next ->
            go
              (foldl' (flip Heap.insert) queue $ map (addCost cost) next)
              (updateCost node cost costs)
