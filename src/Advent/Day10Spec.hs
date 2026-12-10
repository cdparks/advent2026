module Advent.Day10Spec
  ( spec
  ) where

import Advent.Prelude hiding (Empty)

import Advent.Input
import Data.HashMap.Strict qualified as HashMap
import Data.HashMap.Strict ((!))
import Data.PQueue.Min qualified as Q
import Data.PQueue.Min (pattern (:<), pattern Empty)
import Data.Semigroup (Arg(..))

spec :: Spec
spec = reading parseRegions 10 $ do
  it "1" $ \Input{..} -> do
    part1 example `shouldBe` 48384
    part1 problem `shouldBe` 35693199360

  it "2" $ \Input{..} -> do
    part2 example `shouldBe` 11424
    part2 problem `shouldBe` 881654400

part1 :: [Region] -> Int
part1 = product . map bfs

part2 :: [Region] -> Int
part2 = product . mapMaybe aStar

bfs :: Region -> Int
bfs region =
  sum [dists ! p | (p, Start) <- HashMap.toList region]
 where
  dists = getDistMap region

aStar :: Region -> Maybe Int
aStar region =
  evalState (go $ Q.singleton $ Arg 0 (starts, 0)) $ HashMap.singleton starts 0
 where
  starts = sort [p | (p, Start) <- HashMap.toList region]
  goals = sort [p | (p, Goal) <- HashMap.toList region]
  dists = getDistMap region
  getCost rs = gets $ fromMaybe maxBound . HashMap.lookup rs
  go = \case
    Empty -> pure Nothing
    Arg _ (robots, steps) :< qs
      | robots == goals -> pure $ Just steps
      | otherwise -> do
        prevCost <- getCost robots
        if steps > prevCost
          then go qs
          else do
            let steps' = steps + 1
            ps <- fmap catMaybes . for dir4 $ \(dx, dy) -> do
              let
                next = sort
                  [ if n `HashMap.member` region then n else p
                  | p@(x, y) <- robots
                  , let n = (x + dx, y + dy)
                  ]
              cost <- getCost next
              if steps' < cost
                then do
                  let d = maximum $ map (dists !) next
                  modify' $ HashMap.insert next steps'
                  pure $ Just $ Arg (steps' + d) (next, steps')
                else pure Nothing
            go $ qs `Q.union` Q.fromList ps

getDistMap :: Region -> HashMap (Int, Int) Int
getDistMap region = do
  let starts = [(p, 0) | (p, Goal) <- HashMap.toList region]
  go (HashMap.fromList starts) [] starts
 where
  go dists = \cases
    [] [] -> dists
    ps [] -> go dists [] $ reverse ps
    ps ((q, !d):qs)
      | Just prev <- HashMap.lookup q dists
      , prev < d -> go dists ps qs
      | otherwise -> do
        let ns = [(n, d + 1) | n <- neighbors q, n `HashMap.member` region]
        go (HashMap.insert q d dists) (ns <> ps) qs

neighbors :: (Int, Int) -> [(Int, Int)]
neighbors (x, y) = [(x + dx, y + dy) | (dx, dy) <- dir4]

dir4 :: [(Int, Int)]
dir4 = [(0, -1), (0, 1), (-1, 0), (1, 0)] 

type Region = HashMap (Int, Int) Tile

data Tile = Start | Open | Goal
  deriving (Eq, Show)

parseRegions :: Text -> [Region]
parseRegions = map parseRegion . splitOn "\n\n"

parseRegion :: Text -> Region
parseRegion t = HashMap.fromList $ do
  (y, row) <- zip [0..] $ lines t
  (x, col) <- zip [0..] $ unpack row
  case col of
    '@' -> pure ((x, y), Start)
    '.' -> pure ((x, y), Open)
    'S' -> pure ((x, y), Goal)
    _ -> []
