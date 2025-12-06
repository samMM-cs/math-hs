{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Math.Numbers.TypeNat where

data Natural = Zero | Succ Natural

type family (a :: Natural) + (b :: Natural) :: Natural where
  Zero + b = b
  (Succ a) + b = Succ (a + b)

type family Min (a :: Natural) (b :: Natural) :: Natural where
  Min Zero _ = Zero
  Min _ Zero = Zero
  Min (Succ a) (Succ b) = Succ (Min a b)

class ValueLevel (n :: Natural) where
  value :: (Integral i) => i

instance ValueLevel Zero where
  value :: (Integral i) => i
  value = 0

instance (ValueLevel n) => ValueLevel (Succ n) where
  value :: (ValueLevel n, Integral i) => i
  value = value @n + 1

data SNat (n :: Natural) where
  SZero :: SNat Zero
  SSucc :: SNat n -> SNat (Succ n)

data SomeSNat where
  SomeSNat :: SNat n -> SomeSNat

sNatToIntegral :: (Integral i) => SNat n -> i
sNatToIntegral SZero = 0
sNatToIntegral (SSucc n) = 1 + sNatToIntegral n

integralToSNat :: (Integral i) => i -> Maybe SomeSNat
integralToSNat k
  | k < 0 = Nothing
  | k == 0 = Just (SomeSNat SZero)
  | otherwise = case integralToSNat (k - 1) of
      Just (SomeSNat s) -> Just . SomeSNat . SSucc $ s
      Nothing -> Nothing -- should never happen
