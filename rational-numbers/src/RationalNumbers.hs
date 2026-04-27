module RationalNumbers
(Rational,
 abs,
 numerator,
 denominator,
 add,
 sub,
 mul,
 div,
 pow,
 expRational,
 expReal,
 rational) where

import Prelude hiding (div, abs, Rational)
import qualified Prelude as P

-- Data definition -------------------------------------------------------------
data Rational a = a:/a deriving(Eq, Show)

rational :: Integral a => (a, a) -> Rational a
rational (x,y) 
  | y < 0 = fun (-1*x) (-1*y)
  | otherwise = fun x y
  where z = gcd x y
        fun x y = (x `P.div` z) :/ (y `P.div` z) 

-- unary operators -------------------------------------------------------------
abs :: Integral a => Rational a -> Rational a
abs (a:/b) = P.abs a :/ P.abs b

numerator :: Integral a => Rational a -> a
numerator (a:/_) = a

denominator :: Integral a => Rational a -> a
denominator (_:/b) = b

-- binary operators ------------------------------------------------------------
add :: Integral a => Rational a -> Rational a -> Rational a
add (a1:/b1) (a2:/b2) = 
  if numerator res == 0
    then 0 :/ 1
    else res
    where res = (a1*b2 + a2*b1) :/ (b1*b2)

sub :: Integral a => Rational a -> Rational a -> Rational a
sub (a1:/b1) (a2:/b2) = 
  if numerator res == 0
    then 0 :/ 1
    else res
    where res = (a1*b2 - a2*b1) :/ (b1*b2)

mul :: Integral a => Rational a -> Rational a -> Rational a
mul (a1:/b1) (a2:/b2) = (a1 * a2) :/ (b1 * b2)

div :: Integral a => Rational a -> Rational a -> Rational a
div (a1:/b1) (a2:/b2) = (a1*b2) :/ (a2*b1)

pow :: Integral a => Rational a -> a -> Rational a
pow = error "You need to implement this function"

expRational :: Integral a => Floating b => Rational a -> b -> b
expRational = error "You need to implement this function"

expReal :: Floating a => Integral b => a -> Rational b -> a
expReal = error "You need to implement this function"
