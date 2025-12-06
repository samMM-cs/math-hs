{-# LANGUAGE TypeFamilies #-}

module Math.Numbers.Quaternion where

import Math.VectorSpace
  ( InnerProductSpace (innerProduct),
    NormedVectorSpace (..),
    VectorSpace (Scalar, add, scale, (^+^)),
  )

data Quaternion a = Quaternion a (a, a, a) deriving (Show, Eq)

conjugate :: (Num a) => Quaternion a -> Quaternion a
conjugate (Quaternion r v) = Quaternion r (scale (-1) v)

realPart :: Quaternion a -> a
realPart (Quaternion r _) = r

imagPart :: Quaternion a -> (a, a, a)
imagPart (Quaternion _ imag) = imag

i, j, k :: (Num a) => Quaternion a
i = Quaternion 0 (1, 0, 0)
j = Quaternion 0 (0, 1, 0)
k = Quaternion 0 (0, 0, 1)

instance (Floating a) => VectorSpace (Quaternion a) where
  type Scalar (Quaternion a) = a
  add :: Quaternion a -> Quaternion a -> Quaternion a
  add = (+)
  scale :: (Floating a) => Scalar (Quaternion a) -> Quaternion a -> Quaternion a
  scale s q = Quaternion s (0, 0, 0) * q

instance (Floating a) => NormedVectorSpace (Quaternion a)

instance (Floating a) => InnerProductSpace (Quaternion a) where
  innerProduct :: Quaternion a -> Quaternion a -> Scalar (Quaternion a)
  innerProduct p q = realPart $ conjugate p * q + conjugate q * p

instance (Floating a) => Num (Quaternion a) where
  (+) :: Quaternion a -> Quaternion a -> Quaternion a
  (Quaternion a v) + (Quaternion b w) = Quaternion (a + b) (v ^+^ w)
  (*) :: Quaternion a -> Quaternion a -> Quaternion a
  (Quaternion a (b, c, d)) * (Quaternion e (f, g, h)) =
    Quaternion
      (a * e - b * f - c * g - d * h) -- real
      ( a * f + b * e + c * h - d * g, -- i
        a * g - b * h + c * e + d * f, -- j
        a * h - b * g - c * f + d * e -- k
      )
  negate :: Quaternion a -> Quaternion a
  negate (Quaternion r v) = Quaternion (-r) (scale (-1) v)
  abs :: Quaternion a -> Quaternion a
  abs q = Quaternion (norm q) (0, 0, 0)
  signum :: Quaternion a -> Quaternion a
  signum w = w / abs w
  fromInteger :: Integer -> Quaternion a
  fromInteger n = Quaternion (fromInteger n) (0, 0, 0)

instance (Floating a) => Fractional (Quaternion a) where
  fromRational :: (Floating a) => Rational -> Quaternion a
  fromRational r = Quaternion (fromRational r) (0, 0, 0)
  recip :: (Floating a) => Quaternion a -> Quaternion a
  recip w = conjugate w * Quaternion (recip . norm $ w) (0, 0, 0)

instance (Floating a, Eq a) => Floating (Quaternion a) where
  pi :: Quaternion a
  pi = Quaternion pi (0, 0, 0)
  exp :: Quaternion a -> Quaternion a
  exp (Quaternion a v) = Quaternion (exp a * cos n) (scale s v)
    where
      n = norm v
      s = exp a * sin n / n
  log :: Quaternion a -> Quaternion a
  log q@(Quaternion a v) = Quaternion (log n) (scale s v)
    where
      n = norm q
      s = acos (a / n) / norm v
  sin :: Quaternion a -> Quaternion a
  sin (Quaternion a v) = Quaternion (sin a * cosh n) (scale s v)
    where
      n = norm v
      s = cos a * sinh n / n
  cos :: Quaternion a -> Quaternion a
  cos (Quaternion a v) = Quaternion (cos a * cosh n) (scale s v)
    where
      n = norm v
      s = -(sin a * sinh n / n)
  tan :: Quaternion a -> Quaternion a
  tan q = sin q * recip (cos q)
  asin :: Quaternion a -> Quaternion a
  asin q = -(i * log (i * q + sqrt (1 - q * q)))
  acos :: Quaternion a -> Quaternion a
  acos q = -(i * log (q + i * sqrt (1 - q * q)))
  atan :: Quaternion a -> Quaternion a
  atan q = recip (2 * i) * log ((i + q) / (i - q))
  sinh :: Quaternion a -> Quaternion a
  sinh q = (exp q - exp (-q)) / 2
  cosh :: Quaternion a -> Quaternion a
  cosh q = (exp q + exp (-q)) / 2
  tanh :: Quaternion a -> Quaternion a
  tanh q = sinh q * recip (cosh q)
  asinh :: Quaternion a -> Quaternion a
  asinh q = log (q + sqrt (1 + q * q))
  acosh :: Quaternion a -> Quaternion a
  acosh q = log (q + sqrt (q * q - 1))
  atanh :: Quaternion a -> Quaternion a
  atanh q = log ((1 + q) * recip (1 - q)) / 2
