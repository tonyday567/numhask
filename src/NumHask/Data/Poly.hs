{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Sparse univariate polynomials with canonical nonzero coefficients.
--
-- 'Poly' is an arithmetic polynomial in one variable. It is unrelated to the
-- uniform-interface vocabulary of the circuits ecosystem and has no fixed term capacity.
module NumHask.Data.Poly
  ( Poly,
    fromTerms,
    terms,
    coefficient,
    degree,
    leadingCoefficient,
    monomial,
    variable,
    derivative,
    monic,
    polyGcd,
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import NumHask.Prelude
import Prelude qualified as P

-- $setup
-- >>> :m -Prelude
-- >>> :set -XRebindableSyntax
-- >>> import NumHask.Prelude
-- >>> import NumHask.Data.Poly

newtype Poly a = Poly {unPoly :: Map Natural a}
  deriving (Eq, Show)

-- | Construct a polynomial, combining duplicate degrees and removing zero
-- coefficients.
--
-- >>> terms (fromTerms [(2,3),(0,1),(2,-1)] :: Poly Int)
-- [(0,1),(2,2)]
fromTerms :: (Eq a, Additive a) => [(Natural, a)] -> Poly a
fromTerms = Poly . Map.filter (/= zero) . Map.fromListWith (+)

-- | Nonzero terms in ascending degree order.
terms :: Poly a -> [(Natural, a)]
terms = Map.toAscList . unPoly

-- | Coefficient of a degree, defaulting to zero outside the support.
--
-- >>> let p = fromTerms [(0,1),(2,3)] :: Poly Int
-- >>> (coefficient p 0, coefficient p 1, coefficient p 2)
-- (1,0,3)
coefficient :: (Additive a) => Poly a -> Natural -> a
coefficient (Poly coefficients) d = Map.findWithDefault zero d coefficients

-- | Highest nonzero degree, or 'Nothing' for the zero polynomial.
degree :: Poly a -> Maybe Natural
degree = fmap fst . Map.lookupMax . unPoly

-- | Coefficient of the highest nonzero degree.
leadingCoefficient :: Poly a -> Maybe a
leadingCoefficient = fmap snd . Map.lookupMax . unPoly

-- | A monomial, or zero when its coefficient is zero.
monomial :: (Eq a, Additive a) => Natural -> a -> Poly a
monomial d c = fromTerms [(d, c)]

-- | The variable @t@.
variable :: (Eq a, Additive a, Multiplicative a) => Poly a
variable = monomial 1 one

instance (Eq a, Additive a) => Additive (Poly a) where
  Poly left + Poly right = Poly (Map.filter (/= zero) (Map.unionWith (+) left right))
  zero = Poly Map.empty

instance (Eq a, Additive a, Subtractive a) => Subtraction (Poly a) where
  negate (Poly coefficients) = Poly (Map.map negate coefficients)

instance (Eq a, Additive a, Subtractive a) => Subtractive (Poly a)

instance (Eq a, Additive a, Multiplicative a) => Multiplicative (Poly a) where
  Poly left * Poly right =
    Poly $
      Map.filter (/= zero) $
        Map.fromListWith
          (+)
          [ (dl + dr, cl * cr)
          | (dl, cl) <- Map.toAscList left,
            (dr, cr) <- Map.toAscList right
          ]
  one = monomial 0 one

instance (Eq a, Additive a, FromInteger a) => FromInteger (Poly a) where
  fromInteger = monomial 0 . fromInteger

-- | Formal derivative.
--
-- >>> let p = fromTerms [(0,1),(1,1)] :: Poly Int
-- >>> terms (p * p)
-- [(0,1),(1,2),(2,1)]
-- >>> terms (derivative (p * p))
-- [(0,2),(1,2)]
derivative :: (Eq a, Additive a, Multiplicative a, FromInteger a) => Poly a -> Poly a
derivative polynomial = fromTerms (mapMaybe derive (terms polynomial))
  where
    derive (0, _) = Nothing
    derive (d, c) = Just (d P.- 1, c * fromInteger (P.toInteger d))

instance (Eq a, Additive a, Multiplicative a) => MultiplicativeAction (Poly a) where
  type Scalar (Poly a) = a
  Poly coefficients |* scalar = Poly (Map.filter (/= zero) (Map.map (scalar *) coefficients))

instance (Eq a, Additive a, Divisive a) => DivisiveAction (Poly a) where
  Poly coefficients |/ scalar = Poly (Map.filter (/= zero) (Map.map (/ scalar) coefficients))

-- | Leading-coefficient normalization. 'magnitude' is the absolute leading
-- coefficient and 'basis' normalizes the leading coefficient to a sign.
instance (Eq a, Absolute a, Divisive a) => Basis (Poly a) where
  type Mag (Poly a) = a
  type Base (Poly a) = Poly a
  magnitude polynomial = maybe zero abs (leadingCoefficient polynomial)
  basis polynomial
    | polynomial == zero = zero
    | otherwise = polynomial |/ magnitude polynomial

-- | Scale a nonzero polynomial to have leading coefficient one.
--
-- >>> let p = fromTerms [(0,-2),(2,-6)] :: Poly Rational
-- >>> leadingCoefficient (basis p) == Just (negate one)
-- True
-- >>> leadingCoefficient (monic p) == Just one
-- True
monic :: (Eq a, Additive a, Divisive a) => Poly a -> Poly a
monic polynomial
  | polynomial == zero = zero
  | otherwise = polynomial |/ fromMaybe one (leadingCoefficient polynomial)

polyDivision :: (Eq a, Field a) => Poly a -> Poly a -> (Poly a, Poly a)
polyDivision dividend divisor
  | divisor == zero = error "NumHask.Data.Poly: division by zero"
  | otherwise = go dividend zero
  where
    divisorDegree = fromMaybe (error "NumHask.Data.Poly: zero divisor degree") (degree divisor)
    divisorLeading = fromMaybe (error "NumHask.Data.Poly: zero divisor coefficient") (leadingCoefficient divisor)
    go remainder quotient = case degree remainder of
      Nothing -> (quotient, zero)
      Just remainderDegree
        | remainderDegree < divisorDegree -> (quotient, remainder)
        | otherwise -> go (remainder - term * divisor) (quotient + term)
        where
          remainderLeading = fromMaybe (error "NumHask.Data.Poly: zero remainder coefficient") (leadingCoefficient remainder)
          term = monomial (remainderDegree P.- divisorDegree) (remainderLeading / divisorLeading)

instance (Eq a, Field a) => Integral (Poly a) where
  divMod dividend divisor = uncurry DivMod (polyDivision dividend divisor)
  quotRem dividend divisor = uncurry QuotRem (polyDivision dividend divisor)

-- | Greatest common divisor normalized to a monic representative.
polyGcd :: (Eq a, Field a) => Poly a -> Poly a -> Poly a
polyGcd left right = monic (go left right)
  where
    go a b
      | b == zero = a
      | otherwise = go b (a `rem` b)

-- $division
--
-- >>> let dividend = fromTerms [(0,1),(3,1)] :: Poly Rational
-- >>> let divisor = fromTerms [(0,1),(2,1)] :: Poly Rational
-- >>> quotRem dividend divisor == QuotRem (fromTerms [(1,1)]) (fromTerms [(0,1),(1,-1)])
-- True
--
-- Repeated factors are visible through the derivative:
--
-- >>> let f = fromTerms [(2,-1),(3,1)] :: Poly Rational
-- >>> polyGcd f (derivative f) == monomial 1 one
-- True
-- >>> monic (f `quot` polyGcd f (derivative f)) == fromTerms [(1,-1),(2,1)]
-- True
