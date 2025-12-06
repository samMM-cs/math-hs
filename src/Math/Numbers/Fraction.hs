module Math.Numbers.Fraction where

import Data.Ratio (denominator, numerator, (%))

data Fraction a where
  (:/) :: (Integral a) => a -> a -> Fraction a

instance (Show a) => Show (Fraction a) where
  show :: (Show a) => Fraction a -> String
  show (n :/ d) = show n ++ " :/ " ++ show d

(//) :: (Integral a) => a -> a -> Fraction a
a // b = simplify $ a :/ b

simplify :: (Integral a) => Fraction a -> Fraction a
simplify (n :/ d) = n' :/ d'
  where
    n' = n `div` factor
    d' = d `div` factor
    factor = gcd n d

instance Eq (Fraction a) where
  (==) :: Fraction a -> Fraction a -> Bool
  (n1 :/ d1) == (n2 :/ d2) = n1 * d2 == n2 * d1

instance Ord (Fraction a) where
  compare :: Fraction a -> Fraction a -> Ordering
  compare (n1 :/ d1) (n2 :/ d2) = compare (n1 * d2) (n2 * d1)

instance (Integral a) => Num (Fraction a) where
  (+) :: Fraction a -> Fraction a -> Fraction a
  (n1 :/ d1) + (n2 :/ d2) = simplify $ (n1 * d2 + n2 * d1) :/ (d1 * d2)
  (-) :: Fraction a -> Fraction a -> Fraction a
  (n1 :/ d1) - (n2 :/ d2) = simplify $ (n1 * d2 - n2 * d1) :/ (d1 * d2)
  (*) :: Fraction a -> Fraction a -> Fraction a
  (n1 :/ d1) * (n2 :/ d2) = simplify $ (n1 * n2) :/ (d1 * d2)
  negate :: Fraction a -> Fraction a
  negate (n :/ d) = simplify $ negate n :/ d
  abs :: Fraction a -> Fraction a
  abs (n :/ d) = simplify $ abs n :/ abs d
  signum :: Fraction a -> Fraction a
  signum f = f / abs f
  fromInteger :: Integer -> Fraction a
  fromInteger n = fromInteger n :/ 1

instance (Integral a) => Fractional (Fraction a) where
  (/) :: (Num a) => Fraction a -> Fraction a -> Fraction a
  (n1 :/ d1) / (n2 :/ d2) = simplify $ (n1 * d2) :/ (d1 * n2)
  fromRational :: (Num a) => Rational -> Fraction a
  fromRational r = fromInteger (numerator r) :/ fromInteger (denominator r)

instance (Integral a) => Real (Fraction a) where
  toRational :: (Integral a) => Fraction a -> Rational
  toRational (n :/ d) = toInteger n % toInteger d

instance (Integral a) => RealFrac (Fraction a) where
  properFraction :: (Integral a, Integral b) => Fraction a -> (b, Fraction a)
  properFraction (x :/ y) = (fromInteger (toInteger q), r :/ y)
    where
      (q, r) = quotRem x y