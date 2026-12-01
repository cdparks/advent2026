module Advent.Day01Spec
  ( spec
  ) where

import Advent.Prelude

import Advent.Input
import Advent.Parse

import Data.HashMap.Strict qualified as HashMap

spec :: Spec
spec = parsing (many $ token decimal) 1 $ do
  it "1" $ \Input{..} -> do
    part1 example `shouldBe` 186276
    part1 problem `shouldBe` 30132480

  it "2" $ \Input{..} -> do
    part2 example `shouldBe` 193050
    part2 problem `shouldBe` 13971330

part1 :: [Int] -> Int
part1 = solve Down 3

part2 :: [Int] -> Int
part2 = solve id 3

solve :: Ord a => (Int -> a) -> Int -> [Int] -> Int
solve key n = 
  product
  . take n
  . map fst
  . sortOn (key . snd)
  . HashMap.toList
  . HashMap.fromListWith (+)
  . map (,1)
