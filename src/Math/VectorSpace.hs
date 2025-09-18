{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE TypeFamilies #-}

module Math.VectorSpace where

class (Num (Scalar v)) => VectorSpace v where
  {-# MINIMAL (add | (^+^)), (scale | (*^)) #-}
  type Scalar v
  add :: v -> v -> v
  add = (^+^)
  scale :: Scalar v -> v -> v
  scale = (*^)
  (^+^) :: v -> v -> v
  (^+^) = add
  (^-^) :: v -> v -> v
  (^-^) v1 v2 = v1 ^+^ scale (-1) v2
  (*^) :: Scalar v -> v -> v
  (*^) = scale
  (^*) :: v -> Scalar v -> v
  (^*) = flip scale

class (VectorSpace v) => NormedVectorSpace v where
  norm :: v -> Scalar v
  default norm :: (Floating (Scalar v), InnerProductSpace v) => v -> Scalar v
  norm v = sqrt $ v ^.^ v

class (NormedVectorSpace v) => InnerProductSpace v where
  {-# MINIMAL innerProduct | (^.^) #-}
  innerProduct :: v -> v -> Scalar v
  innerProduct = (^.^)
  (^.^) :: v -> v -> Scalar v
  (^.^) = innerProduct

instance (Num a) => VectorSpace (a, a) where
  type Scalar (a, a) = a
  add :: (a, a) -> (a, a) -> (a, a)
  add (x1, x2) (y1, y2) = (x1 + y1, x2 + y2)
  scale :: Scalar (a, a) -> (a, a) -> (a, a)
  scale a (x1, x2) = (a * x1, a * x2)

instance (Floating a) => NormedVectorSpace (a, a)

instance (Floating a) => InnerProductSpace (a, a) where
  innerProduct :: (a, a) -> (a, a) -> Scalar (a, a)
  innerProduct (x1, x2) (y1, y2) = x1 * x2 + y1 * y2

instance (Num a) => VectorSpace (a, a, a) where
  type Scalar (a, a, a) = a
  add :: (Num a) => (a, a, a) -> (a, a, a) -> (a, a, a)
  add (x1, x2, x3) (y1, y2, y3) = (x1 + y1, x2 + y2, x3 + y3)
  scale :: (Num a) => Scalar (a, a, a) -> (a, a, a) -> (a, a, a)
  scale a (x1, x2, x3) = (a * x1, a * x2, a * x3)

instance (Floating a) => NormedVectorSpace (a, a, a)

instance (Floating a) => InnerProductSpace (a, a, a) where
  innerProduct :: (a, a, a) -> (a, a, a) -> Scalar (a, a, a)
  innerProduct (x1, x2, x3) (y1, y2, y3) = x1 * y1 + x2 * y2 + x3 * y3

instance (Num a) => VectorSpace (a, a, a, a) where
  type Scalar (a, a, a, a) = a
  add :: (Num a) => (a, a, a, a) -> (a, a, a, a) -> (a, a, a, a)
  add (x1, x2, x3, x4) (y1, y2, y3, y4) = (x1 + y1, x2 + y2, x3 + y3, x4 + y4)
  scale :: (Num a) => Scalar (a, a, a, a) -> (a, a, a, a) -> (a, a, a, a)
  scale a (x1, x2, x3, x4) = (a * x1, a * x2, a * x3, a * x4)

instance (Floating a) => NormedVectorSpace (a, a, a, a)

instance (Floating a) => InnerProductSpace (a, a, a, a) where
  innerProduct :: (a, a, a, a) -> (a, a, a, a) -> Scalar (a, a, a, a)
  innerProduct (x1, x2, x3, x4) (y1, y2, y3, y4) = x1 * y1 + x2 * y2 + x3 * y3 + x4 * y4

instance (Num a) => VectorSpace [a] where
  type Scalar [a] = a
  add :: [a] -> [a] -> [a]
  add = zipWith (+)
  scale :: (Num a) => Scalar [a] -> [a] -> [a]
  scale = map . (*)

instance (Floating a) => NormedVectorSpace [a]

instance (Floating a) => InnerProductSpace [a] where
  innerProduct :: (Floating a) => [a] -> [a] -> Scalar [a]
  innerProduct xs ys = sum $ zipWith (*) xs ys
