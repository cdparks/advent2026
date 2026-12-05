module Advent.Day05Spec
  ( spec
  ) where

import Advent.Prelude

import Advent.Input
import Advent.Parse
import Data.IntSet qualified as IntSet

spec :: Spec
spec = parsing parseOps 5 $ do
  it "1" $ \Input{..} -> do
    part1 example `shouldBe` 4268
    part1 problem `shouldBe` 23141

  it "2" $ \Input{..} -> do
    part2 example `shouldBe` 35332647
    part2 problem `shouldBe` 40354128

part1 :: [Op] -> Int
part1 = solve (<3)

part2 :: [Op] -> Int
part2 = solve (`seq` True)

solve :: (Int -> Bool) -> [Op] -> Int
solve ok ops = go [] [(0, 0)] mempty
 where
  go = \cases
    [] [] seen -> sum $ IntSet.toList seen
    ps [] seen -> go [] (reverse ps) seen
    ps ((n, q):qs) seen -> do
      let xs = [x | x <- step q <$> ops, x < 10000, ok n, x `IntSet.notMember` seen]
      go (map (n+1,) xs <> ps) qs $ seen `IntSet.union` IntSet.fromList xs

step :: Int -> Op -> Int
step acc = \case
  Put i -> acc * 10 + i
  Mul i -> acc * i
  Div i -> acc `div` i
  Del   -> acc `div` 10
  Oct   -> convert id 8 acc
  Map f -> convert f 10 acc

convert :: (Int -> Int) -> Int -> Int -> Int
convert f base = go 1 0
 where
  go s acc n = do
    let (d, m) = n `divMod` base
    let acc' = acc + f(m) * s
    if d == 0 then acc' else go (s * 10) acc' d

data Op
  = Put Int
  | Mul Int
  | Div Int
  | Del
  | Oct
  | Map (Int -> Int)

parseOps :: Parser [Op]
parseOps = many $ token $ sym "[" *> parseOp <* sym "]"
 where
  parseOp :: Parser Op
  parseOp = choice
    [ sym "*" *> fmap Mul decimal
    , sym "/" *> fmap Div decimal
    , Oct <$ sym "oct"
    , Del <$ sym "bksp"
    , do n <- decimal
         m <- optional $ sym "->" *> decimal
         pure $ maybe (Put n) (Map . f n) m
    ]
  f src dst d = if d == src then dst else d
