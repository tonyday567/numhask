-- | Additive classes
module NumHask.Algebra.Additive
  ( Additive (..),
    Sum (..),
    sum,
    accsum,
    Subtraction (..),
    Subtractive (..),
  )
where

import Data.Int (Int16, Int32, Int64, Int8)
import Data.Semigroup (Semigroup (..))
import Data.Traversable (mapAccumL)
import Data.Word (Word, Word16, Word32, Word64, Word8)
import GHC.Natural (Natural (..))
import Prelude (Bool, Double, Eq, Float, Int, Integer, Ord, Show, fromInteger)
import Prelude qualified as P

-- $setup
--
-- >>> :m -Prelude
-- >>> :set -XRebindableSyntax
-- >>> import NumHask.Prelude

-- | or [Addition](https://en.wikipedia.org/wiki/Addition)
--
-- For practical reasons, we begin the class tree with 'NumHask.Algebra.Additive.Additive'.  Starting with  'NumHask.Algebra.Group.Associative' and 'NumHask.Algebra.Group.Unital', or using 'Data.Semigroup.Semigroup' and 'Data.Monoid.Monoid' from base tends to confuse the interface once you start having to disinguish between (say) monoidal addition and monoidal multiplication.
--
-- > zero + a == a
-- > a + zero == a
-- > (a + b) + c == a + (b + c)
-- > a + b == b + a
--
-- By convention, (+) is regarded as commutative, but this is not universal, and the introduction of another symbol which means non-commutative addition seems a bit dogmatic.
--
-- >>> zero + 1
-- 1
--
-- >>> 1 + 1
-- 2
--
-- >>> 2 + zero == (2 :: Int)
-- True
--
-- >>> (1 + 2) + 3 == 1 + (2 + 3)
-- True
--
-- >>> 2 + 3 == 3 + 2
-- True
class Additive a where
  infixl 6 +
  (+) :: a -> a -> a

  zero :: a

-- | A wrapper for an Additive which distinguishes the additive structure
--
-- @since 0.11.1
newtype Sum a = Sum
  { getSum :: a
  }
  deriving (Eq, Ord, Show)

instance (Additive a) => P.Semigroup (Sum a) where
  Sum a <> Sum b = Sum (a + b)

instance (Additive a) => P.Monoid (Sum a) where
  mempty = Sum zero

deriving instance (Additive a) => Additive (Sum a)

-- | Compute the sum of a 'Data.Foldable.Foldable'.
--
-- >>> sum [0..10]
-- 55
sum :: (Additive a, P.Foldable f) => f a -> a
sum = getSum P.. P.foldMap Sum

-- | Compute the accumulating sum of a 'Data.Traversable.Traversable'.
--
-- >>> accsum [0..10]
-- [0,1,3,6,10,15,21,28,36,45,55]
accsum :: (Additive a, P.Traversable f) => f a -> f a
accsum = P.snd P.. mapAccumL (\a b -> (a + b, a + b)) zero

-- | Law-lite subtraction: an additive group's operations without claiming the
-- group cancellation laws.
--
-- > a - b == a + negate b
-- > negate a == zero - a
--
-- Group-cancellation laws such as @a - a == zero@ and @a + negate a == zero@
-- are NOT claimed at this level; they belong to 'Subtractive'.
--
-- >>> negate 1
-- -1
--
-- >>> 1 - 2
-- -1
--
-- >>> negate 2 == zero - (2 :: Int)
-- True
class (Additive a) => Subtraction a where
  {-# MINIMAL (-) | negate #-}

  negate :: a -> a
  negate a = zero - a

  infixl 6 -
  (-) :: a -> a -> a
  a - b = a + negate b

-- | or [Subtractive](https://en.wikipedia.org/wiki/Group_(mathematics))
--
-- 'Subtractive' is the group-cancellation marker over 'Subtraction': its
-- methods are the single 'negate' and '(-)' inherited from 'Subtraction', and
-- its laws claim cancellation:
--
-- > a - a == zero
-- > negate a == zero - a
-- > negate a + a == zero
-- > a + negate a == zero
--
-- >>> 2 - 2 == (zero :: Int)
-- True
--
-- >>> negate 2 == zero - (2 :: Int)
-- True
--
-- >>> negate 2 + 2 == (zero :: Int)
-- True
--
-- >>> 2 + negate 2 == (zero :: Int)
-- True
class (Subtraction a) => Subtractive a

instance Additive Double where
  (+) = (P.+)
  zero = 0

instance Subtraction Double where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Double

instance Additive Float where
  (+) = (P.+)
  zero = 0

instance Subtraction Float where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Float

instance Additive Int where
  (+) = (P.+)
  zero = 0

instance Subtraction Int where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Int

instance Additive Integer where
  (+) = (P.+)
  zero = 0

instance Subtraction Integer where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Integer

instance Additive Bool where
  (+) = (P.||)
  zero = P.False

instance Additive Natural where
  (+) = (P.+)
  zero = 0

instance Subtraction Natural where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Natural

instance Additive Int8 where
  (+) = (P.+)
  zero = 0

instance Subtraction Int8 where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Int8

instance Additive Int16 where
  (+) = (P.+)
  zero = 0

instance Subtraction Int16 where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Int16

instance Additive Int32 where
  (+) = (P.+)
  zero = 0

instance Subtraction Int32 where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Int32

instance Additive Int64 where
  (+) = (P.+)
  zero = 0

instance Subtraction Int64 where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Int64

instance Additive Word where
  (+) = (P.+)
  zero = 0

instance Subtraction Word where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Word

instance Additive Word8 where
  (+) = (P.+)
  zero = 0

instance Subtraction Word8 where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Word8

instance Additive Word16 where
  (+) = (P.+)
  zero = 0

instance Subtraction Word16 where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Word16

instance Additive Word32 where
  (+) = (P.+)
  zero = 0

instance Subtraction Word32 where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Word32

instance Additive Word64 where
  (+) = (P.+)
  zero = 0

instance Subtraction Word64 where
  (-) = (P.-)
  negate = P.negate

instance Subtractive Word64

instance (Additive b) => Additive (a -> b) where
  f + f' = \a -> f a + f' a
  zero _ = zero

instance (Subtraction b) => Subtraction (a -> b) where
  f - f' = \a -> f a - f' a
  negate f = negate P.. f

instance (Subtractive b) => Subtractive (a -> b)
