module Advent.Point
  ( Point(..)
  , pattern N
  , pattern E
  , pattern S
  , pattern W
  , zero
  , add
  , sub
  , mul
  , scale
  , mirror
  , dir4
  ) where

import Advent.Prelude

data Point = Point
  { x :: {-# UNPACK #-} !Int
  , y :: {-# UNPACK #-} !Int
  }
  deriving stock (Eq, Ord, Show)

instance Num Point where
  (+) = add
  {-# INLINE (+) #-}
  (*) = mul
  {-# INLINE (*) #-}
  (-) = sub
  {-# INLINE (-) #-}
  fromInteger i = Point (fromInteger i) (fromInteger i)
  {-# INLINE fromInteger #-}
  abs p = Point (abs p.x) (abs p.y)
  {-# INLINE abs #-}
  signum p = Point (signum p.x) (signum p.y)
  {-# INLINE signum #-}

instance Hashable Point where
  hashWithSalt salt Point{..} = salt `hashWithSalt` x `hashWithSalt` y
  {-# INLINE hashWithSalt #-}

zero :: Point
zero = Point 0 0
{-# INLINE zero #-}

add :: Point -> Point -> Point
add p q = Point (p.x + q.x) (p.y + q.y)
{-# INLINE add #-}

sub :: Point -> Point -> Point
sub p q = Point (p.x - q.x) (p.y - q.y)
{-# INLINE sub #-}

mul :: Point -> Point -> Point
mul p q = Point (p.x * q.x) (p.y * q.y)
{-# INLINE mul #-}

scale :: Int -> Point -> Point
scale i = mul $ Point i i
{-# INLINE scale #-}

mirror :: Point -> Maybe Point
mirror = \case
  N -> Just S
  E -> Just W
  S -> Just N
  W -> Just E
  _ -> Nothing

dir4 :: [Point]
dir4 = [N, E, S, W]

pattern N :: Point
pattern N = Point 0 (-1)

pattern E :: Point
pattern E = Point 1 0

pattern S :: Point
pattern S = Point 0 1

pattern W :: Point
pattern W = Point (-1) 0

