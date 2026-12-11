module Year2026.Day6 (partOne, partTwo) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Dijkstra2 qualified as Dijkstra
import MeLude
import Util (maximumByKey, readInt, split, splitOnce)

parse :: String -> Either String [(Int, [Int])]
parse input = do
  let parseLine line = maybeToEither ("Failed to parse line: " <> line) $ do
        (node, connections) <- splitOnce '-' line
        node <- eitherToMaybe $ readInt node
        connections <- eitherToMaybe $ traverse readInt $ split ',' connections
        pure (node, connections)
  traverse parseLine $ filter (not . null) $ lines input

normalize :: [(Int, [Int])] -> Map Int (Set Int)
normalize = foldl' addConnection mempty
 where
  addConnection map (node, conns) = foldl' (addMirror node) (Map.alter (merge conns) node map) conns

  addMirror node map conn = Map.alter (merge [node]) conn map

  merge conns Nothing = Just $ Set.fromList conns
  merge conns (Just before) = Just $ Set.union before $ Set.fromList conns

partOne :: String -> Either String String
partOne input = do
  nodes <- normalize <$> parse input
  let corners = map fst $ filter (\(n, connections) -> Set.size connections == 2) $ Map.assocs nodes
  let edges node = map (1,) $ fromMaybe [] $ fmap Set.toList $ Map.lookup node nodes
  let costsFromCorners = map (\corner -> snd $ Dijkstra.findEndNode edges corner (const False)) corners
  let distanceToEdge node = maybeToEither ("Couldn't find path from node " <> show node <> " to all corners") do
        minimum <$> traverse (Map.lookup node) costsFromCorners
  distances <- traverse (\node -> (node,) <$> distanceToEdge node) (Map.keys nodes)
  Right $ show $ fmap fst $ maximumByKey snd distances

partTwo :: String -> Either String String
partTwo input = do
  Left "TODO"

