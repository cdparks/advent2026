module Advent.Day09Spec
  ( spec
  ) where

import Advent.Prelude

import Advent.Input
import Data.HashMap.Strict qualified as HashMap
import Data.HashMap.Strict ((!))
-- import Data.DisjointSet (DisjointSet)
-- import Data.DisjointSet qualified as DisjointSet

spec :: Spec
spec = reading parseGrid 9 $ do
  it "1" $ \Input{..} -> do
    part1 example `shouldBe` 290521
    part1 problem `shouldBe` 8019015902

  it "2" $ \Input{..} -> do
    pendingWith "not implemented"
    part2 example `shouldBe` 662985
    part2 problem `shouldBe` 0

part1 :: Grid -> Int
part1 = sum . fmap (uncurry pointCost) . HashMap.toList . solve

part2 :: Grid -> Int
part2 _ = 0

{-
part2 :: Grid -> Int
part2 = sum . fmap (uncurry pointCost) . HashMap.toList . complete . solve

data S = S
  { circuits :: DisjointSet (Int, Int)
  , changed :: Bool
  }

complete :: Grid -> Grid
complete = (`evalState` s0) . fixed changed step
 where
  changed s = (s.changed, s { changed = Falsed })
  s0 = undefined
  step = pure
-}

solve :: Grid -> Grid
solve =
  (`evalState` False) . fixed (,False) step
 where
  step g = (`HashMap.traverseWithKey` g) $ \p -> \case
    O | Just t' <- pick p g -> t' <$ put True
    other -> pure other

  pick p g = do
    let ns = neighbors p g
    (d1, d2) <- asum
      [ do [d1, d2] <- pure [d | (_, d) <- ns]
           pure (d1, d2)
      , do [d1, d2] <- pure [d | (t, d) <- ns, t /= O]
           pure (d1, d2)
      ]
    pure $ d1 .|. d2

  neighbors (x, y) g = do
    (dir, dx, dy) <- [(N, 0, -1), (S, 0, 1), (W, -1, 0), (E, 1, 0)]
    t <- maybeToList $ HashMap.lookup (x + dx, y + dy) g
    guard $ elem t $ valid ! dir
    pure (t, dir)

fixed
  :: MonadState s m
  => (s -> (Bool, s))
  -> (a -> m a)
  -> a
  -> m a
fixed select step = go
 where
  go x = do
    x' <- step x
    changed <- state select
    if changed then go x' else pure x

parseGrid :: Text -> Grid
parseGrid t = HashMap.fromList $ do
  (y, row) <- zip [0..] $ lines t
  (x, col) <- zip [0..] $ unpack row
  tile <- maybeToList $ HashMap.lookup col fromChar
  pure ((x, y), tile)

pointCost :: (Int, Int) -> Dir -> Int
pointCost (x, y) = (*(1 + y + x * 1000)) . (cost !)

cost :: HashMap Dir Int
cost = HashMap.fromList
  [ (N .|. S, 2)
  , (E .|. W, 3)
  , (S .|. E, 5)
  , (S .|. W, 7)
  , (N .|. E, 11)
  , (N .|. W, 13)
  , (O, 0)
  ]

valid :: HashMap Dir [Tile]
valid = HashMap.fromList
  [ (N, [O, N .|. S, S .|. E, S .|. W])
  , (S, [O, N .|. S, N .|. E, N .|. W])
  , (W, [O, E .|. W, S .|. E, N .|. E])
  , (E, [O, E .|. W, S .|. W, N .|. W])
  ]

fromChar :: HashMap Char Tile
fromChar = HashMap.fromList
  [ ('.', O)
  , ('|', N .|. S)
  , ('-', E .|. W)
  , ('F', S .|. E)
  , ('7', S .|. W)
  , ('L', N .|. E)
  , ('J', N .|. W)
  ]

toChar :: HashMap Tile Char
toChar = HashMap.fromList
  [ (O, '.')
  , (N .|. S, '|')
  , (E .|. W, '-')
  , (S .|. E, 'F')
  , (S .|. W, '7')
  , (N .|. E, 'L')
  , (N .|. W, 'J')
  ]

_printGrid :: Monad m => Grid -> m ()
_printGrid grid =
  forM_ [0..maxY] $ \y ->
    traceM $ do
      x <- [0..maxX]
      pure $ fromMaybe '#' $ do
        tile <- HashMap.lookup (x, y) grid
        HashMap.lookup tile toChar
 where
  ps = HashMap.keys grid
  maxX = maximum $ map fst ps
  maxY = maximum $ map snd ps

type Grid = HashMap (Int, Int) Tile

type Tile = Int
type Dir = Int

pattern O :: Dir
pattern O = 0

pattern N :: Dir
pattern N = 1

pattern E :: Dir
pattern E = 2

pattern S :: Dir
pattern S = 4

pattern W :: Dir
pattern W = 8
