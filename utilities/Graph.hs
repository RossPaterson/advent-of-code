-- | Operations on relations and graphs
module Graph (
    -- * Relations
    Relation,
    relation,
    testRelation,
    uniquePerfectMatching,
    -- * Finite graphs
    FiniteGraph,
    tsort,
    scc,
    components,
    maximalCliques,
    -- * Shortest paths
    -- | Neighbours of a node are given by a function, so these operations
    -- can be used on infinite graphs.
    bfs, bfsPaths, shortestPaths,
    shortestDistance,
    -- * Drawing graphs with Graphviz
    directedGV, undirectedGV,
    ) where

import qualified Data.PrioritySearchQueue as PSQ
import Utilities (compose)

import Data.Foldable (fold, toList)
import Data.List
import Data.Maybe
import Data.Tuple (swap)
import Data.Tree
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- Relations

-- | A binary relation, or equivalently a bipartite graph
type Relation a b = Map a (Set b)

-- | Make a relation from a list of pairs
relation :: (Ord a, Ord b) => [(a, b)] -> Relation a b
relation xys =
    Map.fromListWith Set.union [(x, Set.singleton y) | (x, y) <- xys]

-- | Does the relation relate x and y?
testRelation :: (Ord a, Ord b) => Relation a b -> a -> b -> Bool
testRelation r x y = Set.member y (Map.findWithDefault Set.empty x r)

assocs :: Relation a b -> [(a, b)]
assocs r = [(x, y) | (x, ys) <- Map.assocs r, y <- Set.elems ys]

domain :: Relation a b -> Set a
domain = Map.keysSet

codomain :: Ord b => Relation a b -> Set b
codomain = fold

inverse :: (Ord a, Ord b) => Relation a b -> Relation b a
inverse = relation . map swap . assocs

-- | Match each key of the map with one element of the corresponding set,
-- such that each element of the sets is paired with exactly one key.
-- The function assumes that a unique such matching exists, and will
-- fail otherwise.
uniquePerfectMatching :: (Ord a, Ord b) => Relation a b -> Map a b
uniquePerfectMatching = Map.unions . unfoldr match

-- If the graph is non-empty, match the keys which have a unique partner,
-- and remove all paired nodes from the graph.
--
-- If a non-empty bipartite graph has a unique perfect matching, it
-- must be a subgraph of a half graph, and thus must have at least one
-- such pairing.  Moreover, the residual graph must also have a unique
-- perfect matching.
match :: (Ord a, Ord b) => Map a (Set b) -> Maybe (Map a b, Map a (Set b))
match r
  | Map.null r = Nothing
  | any Set.null r || Map.null matches || Set.size matched < Map.size matches =
    error "no unique perfect matching"
  | otherwise = Just (matches, Map.map (`Set.difference` matched) rest)
  where
    matched = Set.fromList (Map.elems matches)
    (matches, rest) = Map.mapEither isSingleton r
    isSingleton s
      | Set.size s == 1 = Left (Set.findMin s)
      | otherwise = Right s

-- Finite graphs

-- | A finite directed graph
type FiniteGraph a = Relation a a

vertices :: Ord a => FiniteGraph a -> Set a
vertices g = domain g <> codomain g

postorder :: Forest a -> [a]
postorder ts = foldr (foldTree postorderNode) [] ts

postorderNode :: a -> [[a] -> [a]] -> [a] -> [a]
postorderNode x fs = compose fs . (x:)

treeToSet :: Ord a => Tree a -> Set a
treeToSet = Set.fromList . toList

dfs :: Ord a => FiniteGraph a -> [a] -> Forest a
dfs g = dfsPrune . unfoldForest (expandNode g)

expandNode :: Ord a => FiniteGraph a -> a -> (a, [a])
expandNode g n = (n, Set.elems (Map.findWithDefault Set.empty n g))

dfsPrune :: Ord a => Forest a -> Forest a
dfsPrune = snd . pruneForest Set.empty

pruneForest :: Ord a => Set a -> Forest a -> (Set a, Forest a)
pruneForest seen ns = fmap catMaybes (mapAccumL pruneTree seen ns)

pruneTree :: Ord a => Set a -> Tree a -> (Set a, Maybe (Tree a))
pruneTree seen (Node n ts)
  | Set.member n seen = (seen, Nothing)
  | otherwise = (seen', Just (Node n ts'))
  where
    (seen', ts') = pruneForest (Set.insert n seen) ts

dff :: Ord a => FiniteGraph a -> Forest a
dff g = dfs g (Set.elems (vertices g))

-- | Topological sort: given an acyclic graph, produces a list of the
-- the vertices of the graph such that each vertex precedes all of its
-- associated vertices.
tsort :: Ord a => FiniteGraph a -> [a]
tsort = reverse . postorder . dff

-- | Strongly connected components in topological order
scc :: Ord a => FiniteGraph a -> [Set a]
scc g = map treeToSet (dfs (inverse g) (tsort g))

undirected :: Ord a => FiniteGraph a -> FiniteGraph a
undirected g = Map.unionWith Set.union g (inverse g)

-- | Connected components of the graph, ignoring the direction of edges
components :: Ord a => FiniteGraph a -> [Set a]
components = map treeToSet . dff . undirected

-- | Maximal cliques of the graph, ignoring the direction of edges
maximalCliques :: Ord a => FiniteGraph a -> [Set a]
maximalCliques = maximalCliquesAux . undirected

-- algorithm of Tsukiyama et al (1977)
maximalCliquesAux :: Ord a => FiniteGraph a -> [Set a]
maximalCliquesAux g = case Map.lookupMin g of
    Nothing -> [Set.empty]
    Just (n, neighbours) ->
        let subcliques = maximalCliquesAux (remove n g) in
        -- maximal cliques that contain n
        (map (Set.insert n) $ maximalSets $
            map (Set.intersection neighbours) subcliques) ++
        -- maximal cliques that don't contain n
        filter (not . (`Set.isSubsetOf` neighbours)) subcliques

-- remove edges connected to the node
remove :: Ord a => a -> FiniteGraph a -> FiniteGraph a
remove n = Map.delete n . Map.map (Set.delete n)

-- select maximal sets from the list
maximalSets :: Ord a => [Set a] -> [Set a]
maximalSets = foldr add_new [] . sortOn Set.size
  where
    add_new s ss
      | any (s `Set.isSubsetOf`) ss = ss
      | otherwise = s : ss

-- Single-source shortest paths

-- | Breadth-first search.
-- @'bfs' f xs!!k@ contains all the unique values reachable from @xs@
-- via @f@ in @k@ steps and no fewer.  All these lists are non-empty (so
-- the whole list is finite if the number of reachable values is finite).
bfs :: Ord a => (a -> [a]) -> [a] -> [[a]]
bfs f = takeWhile (not . null) . map fst . iterate step . new_level Set.empty
  where
    step (xs, seen) = new_level seen (concatMap f xs)
    new_level seen [] = ([], seen)
    new_level seen (x:xs)
      | Set.member x seen = new_level seen xs
      | otherwise = (x:ys, seen')
      where
        (ys, seen') = new_level (Set.insert x seen) xs

-- | @'bfsPaths' f xs!!k@ contains paths @[y0, y1, ..., yk]@ such
-- that @yk@ is a member of @xs@ and every other @yi@ is a member of
-- @f y{i+1}@.  Each reachable @y0@ is represented by a single path of
-- minimal length.
bfsPaths :: Ord a => (a -> [a]) -> [a] -> [[[a]]]
bfsPaths f =
    takeWhile (not . null) . map (map (uncurry (:)) . fst) .
        iterate step . new_level Set.empty . map (flip (,) [])
  where
    step (xps, seen) = new_level seen [(x', x:p) | (x, p) <- xps, x' <- f x]
    new_level seen [] = ([], seen)
    new_level seen (xp@(x, _):xps)
      | Set.member x seen = new_level seen xps
      | otherwise = (xp:ys, seen')
      where
        (ys, seen') = new_level (Set.insert x seen) xps

-- | All nodes reachable from any of the start points
shortestPaths :: Ord a =>
    (a -> [(Int, a)])
        -- ^ adjacent nodes and their edge costs, which must be
        -- non-negative.
    -> [a] -- ^ start nodes
    -> [(Int, a)]
        -- ^ reachable nodes, with shortest distances, in increasing
        -- order of distance
shortestPaths adjacent starts = dijkstra Set.empty start_q
  where
    -- Dijkstra's algorithm
    start_q = foldr (\ s -> PSQ.insert s 0) PSQ.empty starts
    dijkstra done psq = case PSQ.extract psq of
        Nothing -> []
        Just (n, dist_n, psq') ->
            let
                done' = Set.insert n done
                children = [(dist_n + d, child) |
                    (d, child) <- adjacent n, not (Set.member child done')]
            in (dist_n, n):dijkstra done' (foldr adjust psq' children)
    adjust (p, n) psq = PSQ.insert n p psq

-- | Length of the shortest path from the start to the goal, using a
-- heuristic lower bound for better performance
shortestDistance :: Ord a =>
    (a -> [(Int, a)])
        -- ^ adjacent nodes and their edge costs, which must be
        -- non-negative.
    -> (a -> Int)
        -- ^ lower bound on the shortest path to the goal, equal to zero
        -- only at the goal, and consistent with the adjacency function,
        -- i.e. if @(d, n')@ is adjacent to @n@, then @lb n <= lb n' + d@.
    -> a -- ^ start node
    -> Int
        -- ^ length of the shortest path from the start to a node for
        -- which @lb@ is zero
shortestDistance adjacent lower_bound start =
    shifted_dist + lower_bound start
  where
    -- The above properties mean we can simulate A* with Dijkstra's
    -- algorithm by using lower_bound to shift edge costs and adding
    -- lower_bound start to the final distance to compensate.
    shifted_dist =
        fst $ head $ dropWhile ((/= 0) . lower_bound . snd) $
            shortestPaths (shiftWith lower_bound adjacent) [start]

-- Shift a neighbour function by a lowerbound, to bias the search in
-- the direction of the goal.
shiftWith :: (a -> Int) -> (a -> [(Int, a)]) -> a -> [(Int, a)]
shiftWith lb edges n = [(d + lb n' - lb n, n') | (d, n') <- edges n]

-- | Convert graph to Graphviz directed graph format for drawing.
-- Each pair of node names, representing a directed edge, has an attached
-- list of attribute-value pairs.
directedGV :: [(String, String, [(String, String)])] -> String
directedGV = graphviz "digraph" "->"

-- | Convert graph to Graphviz undirected graph format for drawing.
-- Each pair of node names, representing an undirected edge, has an
-- attached list of attribute-value pairs.
undirectedGV :: [(String, String, [(String, String)])] -> String
undirectedGV = graphviz "graph" "--"

graphviz ::
    String -> String -> [(String, String, [(String, String)])] -> String
graphviz gtype edge es =
    unlines ((gtype ++ " aoc {") : map showEdge es ++ ["}"])
  where
    showEdge (c, c', as) =
        "    " ++ c ++ " " ++ edge ++ " " ++ c' ++ showAttrs as ++ ";"
    showAttrs [] = ""
    showAttrs as =
        " [" ++ intercalate "," [n ++ "=" ++ v | (n, v) <- as] ++ "]"
