{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE FlexibleInstances #-}

import Prelude hiding ((+), (-), (*), negate, (/), (^), mod, div)

data Nat = Zero | Succ Nat
    deriving ((Eq), (Ord))

instance Show Nat where
    show Zero = "0"
    show n    = reverse (aux n)
      where
        aux Zero = ""
        aux x    = natToChar r : aux q
            where
                (q, r) = divModNat x ten

class MyNum a where
    (+) ::  a -> a -> a
    (-) :: a -> a -> a
    (*) :: a -> a -> a
    (/) :: a -> a -> Rat

class MyExp base exp result | base exp -> result where
    (^) :: base -> exp -> result

class MyNum a => MyWhole a where
    div :: a -> a -> a
    mod :: a-> a -> a

divModNat :: Nat -> Nat -> (Nat, Nat)
divModNat num denom
    | num < denom = (Zero, num)
    | otherwise   = (Succ q, r)
    where
        (q, r) = divModNat (num - denom) denom 

iZero = int Zero
rZero = Q iZero (int one)

one = Succ Zero
two = Succ one
three = Succ two
four = Succ three
five = Succ four
six = Succ five
seven = Succ six
eight = Succ seven
nine = Succ eight
ten = Succ nine

natToChar :: Nat -> Char
natToChar n
    | n == Zero  = '0'
    | n == one   = '1'
    | n == two   = '2'
    | n == three = '3'
    | n == four  = '4'
    | n == five  = '5'
    | n == six   = '6'
    | n == seven = '7'
    | n == eight = '8'
    | n == nine  = '9'
    | otherwise  = error "Not a single digit!"

safeQ :: Integ -> Integ -> Rat
safeQ _ y | y == iZero = error "Division by zero"
safeQ a b = Q a b

antec :: Nat -> Nat
antec Zero = Zero
antec (Succ x) = x

instance MyNum Nat where
    x + Zero = x
    x + y = Succ (x + antec y)
    
    x - Zero = x
    x - y = (antec x) - (antec y)

    x * Zero = Zero
    x * y = x + (x * (antec y))
    
    x / Zero = error "Division by zero not possible"
    Zero / y = rZero
    x / y = safeQ (int x) (int y)

instance MyExp Nat Nat Nat where
    x ^ Zero = one
    x ^ y = x * (x ^ (antec y))

instance MyExp Integ Nat Integ where
    x ^ Zero = int one
    x ^ y = x * (x ^ (antec y))

instance MyExp Integ Integ Rat where
    x ^ y
        | isNegative y = (safeQ (int one) x) ^ (absoluteValue y)
        | otherwise    = (safeQ x (int one)) ^ (absoluteValue y)

instance MyExp Rat Nat Rat where
    x ^ Zero = safeQ (int one) (int one)
    x ^ y = x * (x ^ (antec y))

instance MyExp Rat Integ Rat where
    (Q a b) ^ y
        | isNegative y = (safeQ b a) ^ absoluteValue y
        | otherwise    = (safeQ a b) ^ absoluteValue y

instance MyWhole Nat where
    x `mod` Zero = error "Division by zero not possible"
    Zero `mod` y = Zero
    x `mod` y = snd (divModNat x y)

    x `div` Zero = error "Division by zero not possible"
    Zero `div` y = Zero
    x `div` y = fst (divModNat x y)

data Integ = Z Nat Nat

instance Show Integ where
    show (Z n1 n2) = if n1 >= n2 then show (n1 - n2) else "-" ++ show (n2 - n1)


instance Eq Integ where
    (Z a b) == (Z c d) = (a + d) == (b + c)

instance Ord Integ where
    (Z a b) `compare` (Z c d) = (a + d) `compare` (b + c)

instance MyNum Integ where
    (Z a b) + (Z c d) = Z (a + c) (b + d)
    (Z a b) - (Z c d) = Z (a + d) (b + c)
    (Z a b) * (Z c d) = Z ((a * c) + (b * d)) ((a * d) + (b * c))
    x / iZero = error "Division by zero not allowed"
    x / y = Q x y

instance MyWhole Integ where
    x `div` y
        | (isNegative x) == (isNegative y) = natDiv
        | otherwise = negate natDiv
	where natDiv = int ((absoluteValue x) `div` (absoluteValue y))
    x `mod` y
        | (isNegative x) == (isNegative y) = natMod
        | otherwise = negate natMod
	where natMod = int ((absoluteValue x) `mod` (absoluteValue y))


negate :: Integ -> Integ
negate (Z a b) = Z b a

neg :: Nat -> Integ
neg x = Z Zero x

isNegative :: Integ -> Bool
isNegative (Z a b) = a < b

int :: Nat -> Integ
int x = Z x Zero

absoluteValue :: Integ -> Nat
absoluteValue (Z a b) = if a >= b then a - b else b - a


data Rat = Q Integ Integ

instance Show Rat where
    show (Q a b) = show a ++ "/" ++ show b

instance Eq Rat where
    (Q a b) == (Q c d) = (a * d) == (c * b)

instance Ord Rat where
    (Q a b) `compare` (Q c d) = (a * b * d * d) `compare` (c * b * b * d)

instance MyNum Rat where
    (Q a b) * (Q c d) = safeQ (a * c) (b * d)
    (Q a b) + (Q c d) = safeQ ((a * d) + (c * b)) (b * d)
    (Q a b) - (Q c d) = safeQ ((a * d) - (c * b)) (b * d)
    x / (Q a b) = x * (safeQ b a)

main :: IO ()
main = print "Hello"
