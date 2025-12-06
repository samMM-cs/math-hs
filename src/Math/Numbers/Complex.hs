module Math.Numbers.Complex where

data Complex a = a :+ a
  deriving (Show, Eq)

real :: Complex a -> a
real (a :+ _) = a

imag :: Complex a -> a
imag (_ :+ b) = b

conj :: (Num a) => Complex a -> Complex a
conj (a :+ b) = a :+ (-b)

polar :: (RealFloat a) => Complex a -> (a, a)
polar (a :+ b) = (sqrt (a * a + b * b), atan2 b a)

i :: (Num a) => Complex a
i = 0 :+ 1

instance (RealFloat a) => Num (Complex a) where
  (+) :: Complex a -> Complex a -> Complex a
  (a :+ b) + (c :+ d) = (a + c) :+ (b + d)
  (*) :: Complex a -> Complex a -> Complex a
  (a :+ b) * (c :+ d) = (a * c - b * d) :+ (b * c + a * d)
  negate :: Complex a -> Complex a
  negate (a :+ b) = negate a :+ negate b
  abs :: Complex a -> Complex a
  abs (a :+ b) = sqrt (a * a + b * b) :+ 0
  signum :: Complex a -> Complex a
  signum z = z / abs z
  fromInteger :: Integer -> Complex a
  fromInteger n = fromInteger n :+ 0

instance (RealFloat a) => Fractional (Complex a) where
  fromRational :: Rational -> Complex a
  fromRational a = fromRational a :+ 0
  recip :: Complex a -> Complex a
  recip z@(a :+ b) = (a / r ** 2) :+ (b / r ** 2) where (r, _) = polar z

instance (RealFloat a) => Floating (Complex a) where
  pi :: Complex a
  pi = pi :+ 0
  exp :: Complex a -> Complex a
  exp (a :+ b) = (exp a * cos b) :+ (exp a * sin b)
  log :: Complex a -> Complex a
  log z = log r :+ th
    where
      (r, th) = polar z
  sin :: Complex a -> Complex a
  sin z = (exp (i * z) - exp (-(i * z))) / (2 * i)
  cos :: Complex a -> Complex a
  cos z = (exp (i * z) + exp (-(i * z))) / 2
  asin :: Complex a -> Complex a
  asin z = -(i * log (i * z + sqrt (1 - z * z)))
  acos :: Complex a -> Complex a
  acos z = -(i * log (z + sqrt (z * z - 1)))
  atan :: Complex a -> Complex a
  atan z = -(i / 2 * log ((1 + i * z) / (1 - i * z)))
  sinh :: Complex a -> Complex a
  sinh z = -(i * sin (i * z))
  cosh :: Complex a -> Complex a
  cosh z = cos (i * z)
  asinh :: Complex a -> Complex a
  asinh z = log (z + sqrt (z * z + 1))
  acosh :: Complex a -> Complex a
  acosh z = log (z + sqrt (z + 1) * sqrt (z - 1))
  atanh :: Complex a -> Complex a
  atanh z = log ((1 + z) / (1 - z)) / 2
