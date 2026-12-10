module Year2026.Day6 (partOne, partTwo) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Dijkstra qualified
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

data Graph = Graph {nodes :: (Map Int (Set Int)), edges :: [Int]}

instance Dijkstra.World Graph where
  type Pos Graph = Int
  lookupCell node graph | elem node graph.edges = Just $ Dijkstra.Destination 1
  lookupCell node graph = Just $ Dijkstra.Cell 1
  adjacentCells node graph = fromMaybe [] $ fmap Set.toList $ Map.lookup node graph.nodes

partOne :: String -> Either String String
partOne input = do
  nodes <- normalize <$> parse input
  let corners = map fst $ filter (\(n, connections) -> Set.size connections == 2) $ Map.assocs nodes
  let distanceToEdge node = Dijkstra.findSolutionFrom (Graph nodes corners) node
  Right $ show $ maximumByKey (fmap Dijkstra.cost <$> distanceToEdge) $ Map.keys nodes

partTwo :: String -> Either String String
partTwo x = Left "TODO"

