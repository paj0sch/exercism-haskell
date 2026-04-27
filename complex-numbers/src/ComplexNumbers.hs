module ComplexNumbers
(Complex,
 conjugate,
 abs,
 exp,
 real,
 imaginary,
 mul,
 add,
 sub,
 div,
 complex) where

import Prelude hiding (div, abs, exp)
import qualified Prelude as P

-- Data definition -------------------------------------------------------------
data Complex a = a :+ a deriving(Eq, Show)

complex :: (a, a) -> Complex a
complex (r,i) = r :+ i

-- unary operators -------------------------------------------------------------
conjugate :: Num a => Complex a -> Complex a
conjugate (r :+ i) = r :+ (-1 * i)

abs :: Floating a => Complex a -> a
abs (r :+ i) = sqrt (r^2 + i^2)

real :: Num a => Complex a -> a
real (r :+ _) = r

imaginary :: Num a => Complex a -> a
imaginary (_ :+ i) = i

exp :: Floating a => Complex a -> Complex a
exp (r :+ i) = ((e**r) * cos i) :+ sin i
  where e = P.exp 1

-- binary operators ------------------------------------------------------------
mul :: Num a => Complex a -> Complex a -> Complex a
mul (r1:+i1) (r2:+i2) = (r1*r2 - i1*i2) :+ (i2*r1 + i1*r2)

add :: Num a => Complex a -> Complex a -> Complex a
add (r1:+i1) (r2:+i2) = (r1+r2) :+ (i1+i2)

sub :: Num a => Complex a -> Complex a -> Complex a
sub (r1:+i1) (r2:+i2) = (r1-r2) :+ (i1-i2)

div :: Fractional a => Complex a -> Complex a -> Complex a
div (a:+b) (c:+d) = ((a*c+b*d)/(c^2+d^2)) :+ ((b*c-a*d)/(c^2+d^2))
