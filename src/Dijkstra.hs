{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-
  Purely functional implementation of Dijkstra's algorithm

  Based on the Episode #20 of the Haskell Unfolder series

  https://www.youtube.com/live/WHVMjMIJnB4?si=z9bMnnW2vcqEwDeX
-}
module Dijkstra where

import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.List (minimumBy, delete, foldl')

{- Pseudo.code from Wikipedia:
------------------------------------------------------
 1  function Dijkstra(Graph, source):
 2     
 3      for each vertex v in Graph.Vertices:
 4          dist[v] ← INFINITY
 5          prev[v] ← UNDEFINED
 6          add v to Q
 7      dist[source] ← 0
 8     
 9      while Q is not empty:
10          u ← vertex u' in Q with minimum dist[u']
11          Q.remove(u)
12         
13          for each edge (u, v) in Graph:
14              alt ← dist[u] + Graph.Distance(u,v)
15              if alt < dist[v]:
16                  dist[v] ← alt
17                  prev[v] ← u
18
19      return dist[], prev[]
--------------------------------------------------
-}


data Graph v c =
  MkGraph { vertices :: [v]
          , neighbours :: v -> [v]
          , cost :: v -> v -> c
          }

data Info v c =
  MkInfo { dist :: Map v c -- not in map: INFINITY
         , prev :: Map v v -- not in map: UNDEFINED 
         }
         deriving Show 

initialize :: Num c => v -> Info v c
initialize source
    = MkInfo { dist = Map.singleton source 0 
             , prev = Map.empty 
             }

minViewQ :: (Eq v, Ord a) => (v -> a) -> [v] -> Maybe (v, [v]) 
minViewQ _ [] = Nothing
minViewQ f xs = let m = minimumBy (\x y -> compare (f x) (f y)) xs
                in Just (m, delete m xs)
  
data Distance c 
      = Finite c
      | Infinity -- constructor order matters!
      deriving (Show, Eq, Ord)

distanceOf :: Ord v => Info v c -> v -> Distance c
distanceOf info v 
  = case Map.lookup v info.dist of
      Nothing -> Infinity
      Just d -> Finite d

dijkstra :: forall v c. 
            (Ord v, Num c, Ord c) => Graph v c -> v -> Info v c
dijkstra graph source
  = loop graph.vertices (initialize source) 
  where
    loop :: [v] -> Info v c -> Info v c
    loop q info =
      case minViewQ (distanceOf info) q of
        Nothing -> info
        Just (u,q') ->
          case distanceOf info u of
            Infinity ->
              info   -- u cannot lead to a shorter path
            Finite du ->
              let
                update i v =
                  let alt = du + graph.cost u v
                  in if Finite alt < distanceOf i v
                     then
                       MkInfo
                        (Map.insert v alt i.dist)
                        (Map.insert v u   i.prev)
                     else
                       i
                info' = foldl' update info (graph.neighbours u)
              in loop q' info'


-- | Example graph
--
data Vertex = A | B | C | D | E | F | G | H
  deriving (Eq, Ord, Show, Enum)

example :: Graph Vertex Int
example =
  MkGraph
    { vertices = [A .. H]
    , neighbours = \ v ->
        case v of
          A -> [B, C]
          B -> [D]
          C -> [B, E]
          D -> [C, F]
          E -> [D, F]
          F -> []
          G -> [H]
          H -> [G]
    , cost = \ v w ->
        case (v, w) of
          (A, B) -> 4
          (A, C) -> 5
          (B, D) -> 7
          (C, B) -> 3
          (C, E) -> 4
          (D, C) -> 2
          (D, F) -> 1
          (E, D) -> 1
          (E, F) -> 3
          (G, H) -> 5
          (H, G) -> 5
          _ -> error "unconnected vertices"
    }
