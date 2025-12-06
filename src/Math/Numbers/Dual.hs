module Math.Numbers.Dual where

data Dual a = Dual a a
  deriving (Show, Eq)

realPart :: Dual a -> a
realPart (Dual a _) = a

dualPart :: Dual a -> a
dualPart (Dual _ b) = b

conjugate :: (Num a) => Dual a -> Dual a
conjugate (Dual a b) = Dual a (negate b)

norm :: (Fractional a) => Dual a -> a
norm = realPart . abs

instance (Fractional a) => Num (Dual a) where
  (+) :: Dual a -> Dual a -> Dual a
  (Dual a b) + (Dual c d) = Dual (a + c) (b + d)
  (*) :: Dual a -> Dual a -> Dual a
  (Dual a b) * (Dual c d) = Dual (a * c) (b * c + a * d)
  abs :: Dual a -> Dual a
  abs (Dual a _) = Dual a 0
  signum :: Dual a -> Dual a
  signum (Dual a b) = Dual (signum a) (b / a)
  fromInteger :: Integer -> Dual a
  fromInteger n = Dual (fromInteger n) 0
  negate :: Dual a -> Dual a
  negate (Dual a b) = Dual (negate a) (negate b)

instance (Fractional a) => Fractional (Dual a) where
  fromRational :: Rational -> Dual a
  fromRational r = Dual (fromRational r) 0
  recip :: Dual a -> Dual a
  recip (Dual a b) = Dual (1 / a) (negate b / (a * a))

instance (Floating a) => Floating (Dual a) where
  -- for dual numbers f(a+bε) = f(a)+f'(a)bε
  pi :: (Fractional a) => Dual a
  pi = Dual pi 0
  exp :: (Fractional a) => Dual a -> Dual a
  exp (Dual a b) = Dual (exp a) (b * exp a)
  log :: (Fractional a) => Dual a -> Dual a
  log (Dual a b) = Dual (log a) (b / a)
  sin :: (Fractional a) => Dual a -> Dual a
  sin (Dual a b) = Dual (sin a) (b * cos a)
  cos :: (Fractional a) => Dual a -> Dual a
  cos (Dual a b) = Dual (cos a) (-(b * sin a))
  asin :: (Fractional a) => Dual a -> Dual a
  asin (Dual a b) = Dual (asin a) (b / sqrt (1 - a * a))
  acos :: (Fractional a) => Dual a -> Dual a
  acos (Dual a b) = Dual (acos a) (-(b / sqrt (1 - a * a)))
  atan :: (Fractional a) => Dual a -> Dual a
  atan (Dual a b) = Dual (atan a) (b / (1 + a * a))
  sinh :: (Fractional a) => Dual a -> Dual a
  sinh (Dual a b) = Dual (sinh a) (b * cosh a)
  cosh :: (Fractional a) => Dual a -> Dual a
  cosh (Dual a b) = Dual (cosh a) (b * sinh a)
  asinh :: (Fractional a) => Dual a -> Dual a
  asinh (Dual a b) = Dual (asinh a) (b / sqrt (1 + a * a))
  acosh :: (Fractional a) => Dual a -> Dual a
  acosh (Dual a b) = Dual (acosh a) (b / (sqrt (a - 1) * sqrt (a + 1)))
  atanh :: (Fractional a) => Dual a -> Dual a
  atanh (Dual a b) = Dual (atanh a) (b / (1 - a * a))
