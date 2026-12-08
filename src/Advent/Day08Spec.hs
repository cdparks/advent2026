module Advent.Day08Spec
  ( spec
  ) where

import Advent.Prelude

import Advent.Input
import Advent.Parse
import Data.ByteString.Char8 (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Text.Encoding (encodeUtf8)

spec :: Spec
spec = parsing parseParams 8 $ do
  it "1" $ \Input{..} -> do
    part1 example `shouldBe` "dceacbed"
    part1 problem `shouldBe` "dfkhtpfbdhtpvkpf"

  it "2" $ \Input{..} -> do
    part2 example `shouldBe` "edebcaac"
    part2 problem `shouldBe` "kfpvdhtpvkbdhtfp"

part1 :: Params -> ByteString
part1 Params {..} = Char8.pack [pick seed $ i - 1 | i <- [start .. start + len - 1]]

part2 :: Params -> ByteString
part2 Params {..} = part1 Params { start = start + 100000000000000, ..}

pick :: ByteString -> Int -> Char
pick seed i
  | i < Char8.length seed = Char8.index seed i
  | otherwise = do
      let j = i - Char8.length seed
      let n = (isqrt (8 * j + 1) + 1) `div` 2
      let u = j - n * (n - 1) `div` 2
      pick seed $ 2 * n - 2 - u

isqrt :: Int -> Int
isqrt n
  | n < 0 = error "negative"
  | n < 2 = n
  | otherwise = go $ n `div` 2
 where
  go x = do
    let y = (x + n `div` x) `div` 2
    if y >= x then x else go y

data Params = Params
  { seed :: ByteString
  , start :: Int
  , len :: Int
  }

parseParams :: Parser Params
parseParams = do
  sym "Seed:"
  seed <- encodeUtf8 <$> token (takeWhile1 isAlpha)
  sym "Password start:"
  start <- token decimal
  sym "Password length:"
  len <- token decimal
  pure Params{..}
