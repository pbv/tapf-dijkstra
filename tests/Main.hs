{-# LANGUAGE TemplateHaskell #-}
{-
  Property-based testing of a graph algorithm (Dijkstra search)
  without a reference implementation.

  Based on Episode 21 of the Haskell Unfolder series
  https://www.youtube.com/live/ZHB8UAi6cO0?si=DxRowMDFVRFSBFQ9

  See also: "How to specify it! A guide to writing properties of pure
  functions" by J. Hughes

  https://research.chalmers.se/publication/517894/file/517894_Fulltext.pdf
-}

module Main where

import qualified Dijkstra
import           Graph
import qualified Data.Map.Strict as Map
import           Test.QuickCheck
import           System.Exit

-- costs can only increase by addition
prop_costsMonotone :: Cost -> Cost -> Bool
prop_costsMonotone c1 c2
  = c1 <= c1 + c2 


-- if Dijkstra's algorithm returns a path then:
-- (1) it is a valid path in the graph;
-- (2) the cost is correct
-- Without loss of generality, we consider only paths from A to B
prop_pathCorrect :: TestGraph -> Property
prop_pathCorrect gr
  = vertexInGraph A gr && vertexInGraph B gr ==>
    let info = Dijkstra.dijkstra (toDijkstra gr) A
    in case Map.lookup B (Dijkstra.dist info) of
      Nothing -> discard -- no path found; ignore
      Just dist ->       -- found a path
        let path = recoverPath info B
        in
          if not (null path) &&
              head path == A &&
              last path == B
           then             
             case checkPath gr path of
               Just dist' ->
                 counterexample ("invalid distance: "<> show path)
                                  $ dist === dist'
               Nothing -> counterexample ("invalid path: " <> show path)
                                  False
           else
             counterexample ("invalid path: " <> show path) False

-- For every random path in the graph
-- Dijkstra's algorithm returns a path with less-than-or-equal cost
prop_pathShortest :: TestGraph -> Property
prop_pathShortest gr =
  let vs = vertices gr
  in not (null vs) ==>
       forAll (elements vs) $ \v ->
       forAll (sized (genRandomPath gr v)) $
       \(path, d) ->
         let info = Dijkstra.dijkstra (toDijkstra gr) v
             final = last path
         in case Map.lookup final (Dijkstra.dist info) of
              Just d' -> counterexample ("greater distance: " <> show d') $
                              property (d' <= d)
              Nothing -> counterexample "path not found" False
             
                                            
----------------------------------------------------------------
return []

main :: IO ()
main = do
  cond <- $quickCheckAll -- returns a boolean (sucess/failure)
  if cond then exitSuccess else exitFailure
