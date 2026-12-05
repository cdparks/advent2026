module Advent.Day05Spec
  ( spec
  ) where

import Advent.Prelude

import Advent.Input
import Advent.Parse
import Numeric (showOct)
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
part1 = run (<3)

part2 :: [Op] -> Int
part2 = run $ const True

run :: (Int -> Bool) -> [Op] -> Int
run ok ops = go [] [(0, 0)] mempty
 where
  go = \cases
    [] [] seen -> sum $ IntSet.toList seen
    ps [] seen -> go [] (reverse ps) seen
    ps ((n, q):qs) seen -> do
      let xs = [x | x <- runOp q <$> ops, x < 10000, ok n, x `IntSet.notMember` seen]
      go (map (n+1,) xs <> ps) qs $ seen `IntSet.union` IntSet.fromList xs

runOp :: Int -> Op -> Int
runOp acc = \case
  Push i -> acc * 10 + i
  Rep src dst -> rep src dst
  Mul i -> acc * i
  Div i -> acc `div` i
  Oct -> read $ showOct acc ""
  Del -> acc `div` 10
 where
  rep src dst = read [if c == src then dst else c | c <- show acc]

data Op
  = Push Int
  | Rep Char Char
  | Mul Int
  | Div Int
  | Oct
  | Del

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
         s <- optional $ sym "->" *> decimal
         pure $ case s of
           Nothing -> Push n
           Just m -> Rep (chr $ n + ord '0') (chr $ m + ord '0')
    ]
