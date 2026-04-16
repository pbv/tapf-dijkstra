{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-
  Concrete graph representation for testing
-}
module Graph where

import           Test.QuickCheck
import           Data.List (nub)
import           Data.Maybe(isJust)
import qualified Data.Map.Strict as Map
import           Data.Map.Strict(Map)
import qualified Dijkstra

-- a graph is a finite map from pairs of vertices to costs;
-- this way we can show counterexamples
newtype TestGraph 
  = MkTestGraph { edges :: Map (Vertex,Vertex) Cost }

instance Show TestGraph where
  showsPrec _ gr = showString "fromEdges " . shows (toEdges gr)

-- costs are integers; the newtype instance allows
-- for custom Arbitrary instance
newtype Cost = Cost Int
  deriving (Eq, Ord, Show, Num)

-- a vertex; letters for first 5 and numbered after
data Vertex = A | B | C | D | E | Vertex Int
  deriving (Eq, Ord, Show)

allVertices :: [Vertex]
allVertices = [A,B,C,D,E] ++ map Vertex [6..] 

-- a path is just a list of vertices
type Path = [Vertex]


-- convert to/from list of edges
toEdges :: TestGraph -> [((Vertex,Vertex),Cost)]
toEdges = Map.toList . edges

fromEdges :: [((Vertex,Vertex),Cost)] -> TestGraph 
fromEdges = MkTestGraph . Map.fromList

-- check if a vertex is in a graph
vertexInGraph ::  Vertex -> TestGraph -> Bool
vertexInGraph v = any (\(a,b) -> a==v || b==v) . Map.keys . edges 


-- Convert to Dijkstra's representation
toDijkstra :: TestGraph -> Dijkstra.Graph Vertex Cost
toDijkstra gr
  = Dijkstra.MkGraph { Dijkstra.vertices = vertices gr
                     , Dijkstra.neighbours = neighbours gr
                     , Dijkstra.cost = cost gr
                     }

vertices :: TestGraph -> [Vertex]
vertices =  nub . concatMap (\((u,v),_) -> [u,v]) . toEdges

-- all neighbours of a node
neighbours :: TestGraph -> Vertex -> [Vertex]
neighbours gr v = map fst $ connected gr v

-- all neighbours together with connection cost
connected :: TestGraph -> Vertex -> [(Vertex,Cost)]
connected gr v
  = Map.foldlWithKey (\acc (_,y) c -> (y,c):acc) [] $
    Map.filterWithKey (\(x,y) _ -> x==v) gr.edges

cost :: TestGraph -> Vertex -> Vertex -> Cost
cost gr x y
  = case Map.lookup (x,y) gr.edges of
      Just d -> d
      Nothing -> error "undefined edge cost"

-- recover a path from from Dijkstra's result
-- NB: this does not check if the path is valid in the graph
recoverPath :: Dijkstra.Info Vertex Cost -> Vertex -> Path
recoverPath info end = go end []
  where
    go v acc
      = case Map.lookup v info.prev of
          Just u -> go u (v:acc)
          Nothing -> (v:acc)

  
-- check if a path is valid and if so get its cost
checkPath :: TestGraph -> Path -> Maybe Cost
checkPath gr []        = Nothing -- path can't be empty
checkPath gr (v:vs)
  | vertexInGraph v gr = go 0 v vs
  | otherwise          = Nothing
  where
    go :: Cost -> Vertex -> [Vertex] -> Maybe Cost
    go acc _ [] = Just acc
    go acc u (v:vs)
      = do c <- Map.lookup (u,v) gr.edges
           go (acc+c) v vs

-- same as above but returns a boolean (no cost)
validPath :: TestGraph -> Path -> Bool
validPath gr path = isJust $ checkPath gr path


-- generate a random test graph
genTestGraph :: Int -> Gen TestGraph
genTestGraph size = do
  n <- max 1 <$> choose (0, size)
                          -- number of vertices (at least 1)
  k <- choose (0, 10*n)   -- number of edges (can be 0)
  let vertices = take n allVertices
  let genEdge = do
        a <- elements vertices
        b <- elements vertices
        c <- arbitrary
        return ((a,b),c)
  edges <- vectorOf k genEdge
  return (MkTestGraph $ Map.fromList edges)


-- generate a random path of given length starting from a vertex 
genRandomPath :: TestGraph -> Vertex -> Int -> Gen (Path, Cost)
genRandomPath gr v size = go v size
  where go :: Vertex -> Int -> Gen (Path, Cost)
        go v 0 = return ([v], 0)
        go v n | n>0 = let cs = connected gr v
                       in if null cs then
                            return ([v],0)
                          else do (v',c) <- elements cs
                                  (vs, acc) <- go v' (n-1)
                                  return (v:vs, acc+c)
                                  
                       

-- QuickCheck instances
instance Arbitrary Cost where
  arbitrary = Cost . getNonNegative <$> arbitrary
  shrink (Cost c) = Cost <$> shrink c

instance Arbitrary TestGraph where
  arbitrary = sized genTestGraph
  shrink = map fromEdges . shrinkList shrinkEdge . toEdges
    where
      shrinkEdge :: ((Vertex,Vertex),Cost) -> [((Vertex,Vertex),Cost)]
      shrinkEdge ((a,b),c) = [((a,b),c') | c'<-shrink c]



  
