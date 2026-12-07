module Advent.Day06Spec
  ( spec
  ) where

import Advent.Prelude

import Advent.Input
import Advent.Parse
import Data.HashMap.Strict qualified as HashMap
import Data.HashSet qualified as HashSet

spec :: Spec
spec = parsing toGraph 6 $ do
  it "1" $ \Input{..} -> do
    part1 example `shouldBe` Just 6
    part1 problem `shouldBe` Just 1625

  it "2" $ \Input{..} -> do
    part2 example (zip [1..] [(11, 20), (10, 22), (12, 20)]) 7 `shouldBe` Just (12, 22)
    part2 problem (zip [1..] [(47, 30), (29, 59), (56, 35)]) 2026 `shouldBe` Just (27, 54)

part1 :: Graph -> Maybe Int
part1 graph =
  listToMaybe [p | (p, d) <- HashMap.toList ds, HashSet.size d == 1]
 where
  ds = mapIntersections
    [ bfs graph src
    | (src, dsts) <- HashMap.toList graph
    , HashSet.size dsts == 2
    ]

part2 :: Graph -> [(Int, (Int, Int))] -> Int -> Maybe (Int, Int)
part2 graph srcs target =
  go srcs $ HashMap.keys graph
 where
  go ps = \case
    [] -> Nothing
    n:ns -> do
      let qs = locate graph ps n
      asum
        [ do [q] <- pure qs
             [t] <- pure $ locate graph ((n, q):ps) target
             pure t
        , do [q] <- pure qs
             go ((n, q):ps) ns
        , go ps ns
        ]

locate :: Graph -> [(Int, (Int, Int))] -> Int -> [(Int, Int)]
locate graph srcs target = HashSet.toList $ setIntersections $ do
  (src, (x, y)) <- srcs
  d <- maybeToList $ HashMap.lookup target $ bfs graph src
  pure $ HashSet.fromList
    [ (x + dx, y + dy)
    | dx <- [negate d .. d]
    , dy <- [negate d .. d]
    , abs dx + abs dy == d
    ]

mapIntersections :: (Hashable k, Hashable v) => [HashMap k v] -> HashMap k (HashSet v)
mapIntersections = \case
  [] -> mempty
  h:hs -> do
    let z = HashMap.map HashSet.singleton h
    let f = HashMap.intersectionWith HashSet.insert
    foldr f z hs

setIntersections :: Hashable k => [HashSet k] -> HashSet k
setIntersections = \case
  [] -> mempty
  h:hs -> foldr HashSet.intersection h hs

bfs :: Graph -> Int -> HashMap Int Int
bfs graph origin = go mempty [] [(0, origin)]
 where
   go = \cases
    ds [] [] -> ds
    ds ps [] -> go ds [] ps
    ds ps ((!d, q):qs)
      | q `HashMap.member` ds -> go ds ps qs
      | otherwise -> do
        let ds' = HashMap.insert q d ds
        let d' = d + 1
        let ns = map (d',) $ maybe [] HashSet.toList $ HashMap.lookup q graph
        go ds' (ns <> ps) qs

type Graph = HashMap Int (HashSet Int)

toGraph :: Parser Graph
toGraph = fmap (HashMap.fromListWith HashSet.union . concat) $ many $ token $ do
  src <- decimal
  sym "-"
  dsts <- decimal `sepBy` sym ","
  pure $ (src, HashSet.fromList dsts) : [(dst, HashSet.singleton src) | dst <- dsts]
