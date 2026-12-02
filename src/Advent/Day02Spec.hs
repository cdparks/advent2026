module Advent.Day02Spec
  ( spec
  ) where

import Advent.Prelude

import Advent.Input
import Advent.Parse

import Data.Text qualified as T
import Data.List (elemIndex)

spec :: Spec
spec = parsing takeText 2 $ do
  it "1" $ \Input{..} -> do
    part1 example `shouldBe` 16
    part1 problem `shouldBe` 3337

  it "2" $ \Input{..} -> do
    part2 example `shouldBe` 32
    part2 problem `shouldBe` 5539

part1 :: Text -> Int
part1 = solve id

part2 :: Text -> Int
part2 = solve $ sortOn $ fromJust . (`elemIndex` "rvbgyo")

solve :: ([Char] -> [Char]) -> Text -> Int
solve f =
  fst . foldl' step (0, cycle "roygbv") . f . filter isAlpha . T.unpack
 where
  step (!acc, cs) c = do
    let dst = 1 + fromJust (elemIndex c $ drop 1 cs)
    (acc + dst, drop dst cs)
