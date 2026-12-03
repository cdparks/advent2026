module Advent.Day03Spec
  ( spec
  ) where

import Advent.Prelude

import Advent.Input
import Data.Text qualified as T
import Data.Set qualified as Set

spec :: Spec
spec = reading toPoints 3 $ do
  it "1" $ \Input{..} -> do
    part1 example `shouldBe` 5
    part1 problem `shouldBe` 371

  it "2" $ \Input{..} -> do
    part2 example `shouldBe` 6
    part2 problem `shouldBe` 1907

part1 :: [Point] -> Int
part1 = solve $ \p0 p1 -> p0.x == p1.x && p0.y < p1.y

part2 :: [Point] -> Int
part2 = solve (/=)

-- | tl;dr:
--
-- p0 --------> p1
--  |         | |
--  |        /  |
--  |       /   |
--  | <----+    |
-- p2 --------> p3
--
solve :: (Point -> Point -> Bool) -> [Point] -> Int
solve ok points = length $ nubOrd $ do
  (p0, p1) <- pairs points
  guard $ ok p0 p1
  -- p2: Rotate p0<-->p1 90 degrees clockwise around p0
  let d = Point (p1.x - p0.x) (p1.y - p0.y)
  let p2 = Point (p0.x + d.y) (p0.y - d.x)
  guard $ p2 `Set.member` ps
  -- p3: Translate p2 by the distance from p0 to p1
  let p3 = Point (p2.x + d.x) (p2.y + d.y)
  guard $ p3 `Set.member` ps
  pure $ sort [p0, p1, p2, p3]
 where
  ps = Set.fromList points
  pairs = \case
    [] -> []
    x:xs -> map (x,) xs <> pairs xs

toPoints :: Text -> [Point]
toPoints t = do
  (!y, line) <- zip [0..] $ T.lines t
  (!x, '#') <- zip [0..] $ T.unpack line
  pure Point{..}

data Point = Point
  { x :: {-# UNPACK #-} !Int
  , y :: {-# UNPACK #-} !Int
  }
  deriving stock (Eq, Ord)
