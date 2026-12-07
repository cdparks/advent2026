module Advent.Day07Spec
  ( spec
  , parseInsts
  ) where

import Advent.Prelude

import Advent.Input
import Advent.Parse
import Data.HashMap.Strict qualified as HashMap
import Data.SBV hiding (sym)

spec :: Spec
spec = parsing parseInsts 7 $ do
  it "1" $ \Input{..} -> do
    part1 example "SHOVEL" `shouldBe` Just (10185, 13797)
    part1 problem "SHOVEL" `shouldBe` Just (13048, 18671)

  it "2" $ \Input{..} ->
    part2 problem "X" `shouldReturn` Just (13565, 13915)

part1 :: HashMap Text [Inst] -> Text -> Maybe (Int, Int)
part1 insts target = go mempty [target]
 where
  go m = \case
    [] -> HashMap.lookup target m
    n:ns -> do
      [inst] <- HashMap.lookup n insts
      case inst of
        At p -> go (HashMap.insert n p m) ns
        From (dx, dy) u -> case HashMap.lookup u m of
          Nothing -> go m $ u:n:ns
          Just (x, y) -> go (HashMap.insert n (x + dx, y + dy) m) ns
        Between lhs rhs -> do
          let p1 = HashMap.lookup lhs m
          let p2 = HashMap.lookup rhs m
          next <- asum [Right <$> ((,) <$> p1 <*> p2), Left rhs <$ p1, pure $ Left lhs]
          case next of
            Right ((x1, y1), (x2, y2)) -> go (HashMap.insert n ((x2 + x1) `div` 2, (y2 + y1) `div` 2) m) ns
            Left p -> go m $ p:n:ns

part2 :: HashMap Text [Inst] -> Text -> IO (Maybe (AlgReal, AlgReal))
part2 insts target = fmap extract . sat $ (`evalStateT` mempty) $ do
  for_ (HashMap.toList insts) $ \(node, vs) -> do
    (nodeX, nodeY) <- var node
    for_ vs $ \case
      At (x, y) -> do
        lift $ constrain $ nodeX .== fromIntegral x
        lift $ constrain $ nodeY .== fromIntegral y
      From (dx, dy) u -> do
        (uX, uY) <- var u
        lift $ constrain $ nodeX .== fromIntegral dx + uX
        lift $ constrain $ nodeY .== fromIntegral dy + uY
      Between lhs rhs -> do
        (lhsX, lhsY) <- var lhs
        (rhsX, rhsY) <- var rhs
        lift $ constrain $ nodeX .== (lhsX + rhsX) / 2
        lift $ constrain $ nodeY .== (lhsY + rhsY) / 2
 where
  var s = gets (HashMap.lookup s) >>= \case
    Just v -> pure v
    Nothing -> do
      x <- lift $ sReal $ unpack s <> "_x"
      y <- lift $ sReal $ unpack s <> "_y"
      modify' $ HashMap.insert s (x, y)
      pure (x, y)
  extract res = (,)
    <$> getModelValue (unpack target <> "_x") res
    <*> getModelValue (unpack target <> "_y") res

data Inst
  = At (Int, Int)
  | From (Int, Int) Text
  | Between Text Text
  deriving (Eq, Ord, Show)

parseInsts :: Parser (HashMap Text [Inst])
parseInsts = fmap (HashMap.fromListWith (<>)) . many $ do
  node <- parseNode
  sym "is"
  (node,) <$> choice
    [ parseAt
    , parseBetween
    , parseFrom
    ]
 where
  parseNode = token $ Advent.Parse.takeWhile isAlpha
  parseAt = do
    sym "at"
    x <- token decimal
    sym ","
    y <- token decimal
    pure [At (x, y)]
  parseFrom = do
    dx <- token $ signed decimal
    sym ","
    dy <- token $ signed decimal
    sym "from"
    node <- parseNode
    pure [From (dx, dy) node]
  parseBetween = do
    sym "between"
    p <- parseNode
    sym "and"
    node <- parseNode
    pure [Between p node]
