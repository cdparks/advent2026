module Advent.Day02Spec
  ( spec
  ) where

import Advent.Prelude

import Advent.Input
import Advent.Parse

import Data.Text qualified as T
import Data.Map.Strict qualified as Map

spec :: Spec
spec = parsing takeText 2 $ do
  it "1" $ \Input{..} -> do
    part1 example `shouldBe` 10
    part1 problem `shouldBe` 3337

  it "2" $ \Input{..} -> do
    part2 example `shouldBe` 32
    part2 problem `shouldBe` 5539

part1 :: Text -> Int
part1 = go 0 'r' . filter isAlpha . T.unpack
 where
  go !acc c = \case
    [] -> acc - 1
    d:ds
      | c == d -> go (acc + 1) (next c) ds
      | otherwise -> go (acc + 1) (next c) (d:ds)
  next = fromJust . (`lookup` table)
  table = zip "roygbv" "oygbvr"

part2 :: Text -> Int
part2 =
  go 0 'r' . Map.fromListWith (+) . map (,1) . filter isAlpha . T.unpack
 where
  go !acc c ins = case choose ins c of
    Nothing -> acc
    Just (ins', c', dst) -> go (acc + dst) c' ins'

choose :: Map Char Int -> Char -> Maybe (Map Char Int, Char, Int)
choose ins c = asum $ do
  (dst, c') <- zip [6, 5..1] choices
  let (n, m') = Map.updateLookupWithKey use c' ins
  Just (m', c', dst) <$ guard (isJust n)
 where
  choices = take 6 $ dropWhile (/= c) $ cycle "rvbgyo"
  use _ i
    | i <= 1 = Nothing
    | otherwise = Just $ i - 1
