{-# LANGUAGE TypeFamilies #-}

-- | Algebra for Actions
--
-- Convention: the |'s in the operators point towards the higher-kinded number, representing an operator or action __into__ a structure.
module NumHask.Algebra.Action
  ( AdditiveAction (..),
    (+|),
    SubtractiveAction (..),
    (-|),
    MultiplicativeAction (..),
    (*|),
    DivisiveAction (..),
    (/|),
    Semimodule,
    Module,
    TrivialAction (..),
  )
where

import Data.Kind (Type)
import NumHask.Algebra.Additive (Additive (..), Subtraction (..), Subtractive (..))
import NumHask.Algebra.Multiplicative (Divisive (..), Multiplicative (..))
import NumHask.Algebra.Ring (Distributive, Ring)
import Prelude (Double, Eq, Float, Ord, flip)

-- | Additive Action
--
-- > m |+ zero == m
class
  (Additive (AdditiveScalar m)) =>
  AdditiveAction m
  where
  type AdditiveScalar m :: Type

  infixl 6 |+
  (|+) :: m -> AdditiveScalar m -> m

infixl 6 +|

-- | flipped additive action
--
-- > (+|) == flip (|+)
-- > zero +| m = m
(+|) :: (AdditiveAction m) => AdditiveScalar m -> m -> m
(+|) = flip (|+)

-- | Subtractive Action
--
-- > m |- zero = m
class
  (AdditiveAction m, Subtractive (AdditiveScalar m)) =>
  SubtractiveAction m
  where
  infixl 6 |-
  (|-) :: m -> AdditiveScalar m -> m

infixl 6 -|

-- | Subtraction with the scalar on the left
--
-- > (-|) == (+|) . negate
-- > zero -| m = negate m
(-|) :: (AdditiveAction m, Subtractive m) => AdditiveScalar m -> m -> m
a -| b = a +| negate b

-- | Multiplicative Action
--
-- > m |* one = m
-- > m |* zero = zero
class
  (Multiplicative (Scalar m)) =>
  MultiplicativeAction m
  where
  type Scalar m :: Type

  infixl 7 |*
  (|*) :: m -> Scalar m -> m

infixl 7 *|

-- | flipped multiplicative action
--
-- > (*|) == flip (|*)
-- > one *| m = one
-- > zero *| m = zero
(*|) :: (MultiplicativeAction m) => Scalar m -> m -> m
(*|) = flip (|*)

-- | Divisive Action
--
-- > m |/ one = m
class
  (Divisive (Scalar m), MultiplicativeAction m) =>
  DivisiveAction m
  where
  infixl 7 |/
  (|/) :: m -> Scalar m -> m

-- | left scalar division
--
-- > (/|) == (*|) . recip
-- > one |/ m = recip m
(/|) :: (MultiplicativeAction m, Divisive m) => Scalar m -> m -> m
a /| b = a *| recip b

-- | A <https://en.wikipedia.org/wiki/Module_(mathematics) Module>
--
-- > a *| one == a
-- > (a + b) *| c == (a *| c) + (b *| c)
-- > c |* (a + b) == (c |* a) + (c |* b)
-- > a *| zero == zero
-- > a *| b == b |* a
type Semimodule m = (Distributive (Scalar m), Additive m, MultiplicativeAction m)

type Module m = (Ring (Scalar m), Subtractive m, MultiplicativeAction m)

-- | Scalar self-action for 'Double'.
--
-- This used to live as an orphan in @circuits-stats@ ('Circuit.Stats.ODE')
-- because it was missing from the numhask class hierarchy. Moving it here
-- removes the orphan and makes the action available to any downstream package.
instance MultiplicativeAction Double where
  type Scalar Double = Double
  (|*) = (*)

instance DivisiveAction Double where
  (|/) = (/)

-- | Scalar self-action for 'Float'.
instance MultiplicativeAction Float where
  type Scalar Float = Float
  (|*) = (*)

instance DivisiveAction Float where
  (|/) = (/)

-- | An action of a set of numbers on itself
newtype TrivialAction a = TrivialAction
  { getTrivialAction :: a
  }
  deriving (Eq, Ord, Additive, Subtraction, Subtractive, Multiplicative, Divisive)

instance (Additive a) => AdditiveAction (TrivialAction a) where
  type AdditiveScalar (TrivialAction a) = a
  TrivialAction a |+ b = TrivialAction (a + b)

instance (Subtractive a) => SubtractiveAction (TrivialAction a) where
  TrivialAction a |- b = TrivialAction (a - b)

instance (Multiplicative a) => MultiplicativeAction (TrivialAction a) where
  type Scalar (TrivialAction a) = a
  TrivialAction a |* b = TrivialAction (a * b)

instance (Divisive a) => DivisiveAction (TrivialAction a) where
  TrivialAction a |/ b = TrivialAction (a / b)
