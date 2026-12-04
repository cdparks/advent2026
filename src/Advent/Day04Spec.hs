module Advent.Day04Spec
  ( spec
  ) where

import Advent.Prelude

import Advent.Input
import Data.Text qualified as T
import Data.IntMap.Strict qualified as IntMap

spec :: Spec
spec = reading (fmap T.unpack . T.lines) 4 $ do
  it "1" $ \Input{..} -> do
    part1 example `shouldBe` 16
    part1 problem `shouldBe` 7956

  it "2" $ \Input{..} -> do
    part2 example `shouldBe` 29
    part2 problem `shouldBe` 1768

part1 :: [String] -> Int
part1 = sum . map minPeriod

part2 :: [String] -> Int
part2 = minPeriod . concat

minPeriod :: String -> Int
minPeriod s =
  headDef n [p | p <- [1..n - 1], match p s]
 where
  n = length s

match :: Int -> String -> Bool
match n = go mempty . zip [0..]
 where
  go acc = \case
    [] -> True
    (_, '?'):cs -> go acc cs
    (i, c):cs -> do
      let j = i `mod` n
      case IntMap.lookup j acc of
        Just d -> c == d && go acc cs
        Nothing -> go (IntMap.insert j c acc) cs
