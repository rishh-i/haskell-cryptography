module Crypt ( gcd, smallestCoPrimeOf, computeCoeffs, inverse
             , modPow, genKeys, rsaEncrypt, rsaDecrypt
             , alphaOrd, alphaChr, (<+>), (<->)
             , ecbEncrypt, ecbDecrypt, cbcEncrypt, cbcDecrypt ) where

import Data.Char

import Prelude hiding (gcd)

{-
The advantage of symmetric encryption schemes like AES is that they are efficient
and we can encrypt data of arbitrary size. The problem is how to share the key.
The flaw of the RSA is that it is slow and we can only encrypt data of size lower
than the RSA modulus n, usually around 1024 bits (64 bits for this exercise!).

We usually encrypt messages with a private encryption scheme like AES-256 with
a symmetric key k. The key k of fixed size 256 bits for example is then exchanged
via the aymmetric RSA.
-}

-------------------------------------------------------------------------------
-- PART 1 : asymmetric encryption

-- | Returns the greatest common divisor of its two arguments
gcd :: Int -> Int -> Int
gcd m n 
 | n == 0 = m
 | otherwise = gcd n (mod m n)

{-- with pattern matching:
gcd :: Int -> Int -> Int
gcd m 0 = m
gcd m n = gcd n (mod m n)
 --}


-- | Returns the smallest integer that is coprime with phi
-- |
smallestCoPrimeOf :: Int -> Int
smallestCoPrimeOf m = ncalc 2
 where
  ncalc n
   | gcd m n == 1 = n
   | otherwise = ncalc (n+1)

{-- needed help for getting the head out of the list in the list comprehension method below:
--}
-- smallestCoPrimeOf :: Int -> Int
-- smallestCoPrimeOf m = coprime [n | n <- [2..m], gcd m n == 1]
--  where
--    coprime [] = 2 (saw 2 was required on the test when 1 was the input?)
--    coprime (x:_) = x

-- | Calculates (n^k mod m)
modPow :: Int -> Int -> Int -> Int
modPow n 0 m = mod 1 m
modPow n k m
 | mod k 2 == 0 = modPow p j m
 | otherwise = mod (n * modPow n (k-1) m) m
  where
   j = div k 2
   p = mod (n^2) m

-- | Computes Bézout coefficients for two integers
computeCoeffs :: Int -> Int -> (Int, Int)
computeCoeffs a 0 = (1, 0)
computeCoeffs a b = (v',(u' - q*v'))
 where
   (q, r) = quotRem a b
   (u', v') = computeCoeffs b r


-- | Inverse of n modulo m
{-- Using computeCoeffs and gcd define a function inverse :: Int -> Int -> Int which, given
𝑛 and 𝑚, returns 𝑛−1, the multiplicative inverse of 𝑛 such that 𝑛 𝑛−1 = 1 (mod 𝑚). --}
inverse :: Int -> Int -> Int
inverse n m
 | gcd n m == 1 = mod u m
 | otherwise = 0 -- not sure how to handle non-coprime values
  where
   (u, _) = computeCoeffs n m

{-|
Generates keys pairs (public, private) = ((e, n), (d, n))
given two "large" distinct primes, p and q
-}
genKeys :: Int -> Int -> ((Int, Int), (Int, Int))
genKeys p q = ((e, n), (d, n))
 where
   n = p*q
   y = (p-1) * (q-1)
   e = head [x | x <- [2..], gcd x y == 1]
   d = inverse e y
   

-- | This function performs RSA encryption
rsaEncrypt :: Int        -- ^ value to encrypt
           -> (Int, Int) -- ^ public key
           -> Int
rsaEncrypt x (e, n) = modPow x e n

-- | This function performs RSA decryption
rsaDecrypt :: Int        -- ^ value to decrypt
           -> (Int, Int) -- ^ private key
           -> Int
rsaDecrypt c (d, n) = modPow c d n 

-------------------------------------------------------------------------------
-- PART 2 : symmetric encryption

-- | Returns position of a letter in the alphabet
alphaOrd :: Char -> Int
alphaOrd c = ord c - ord 'a'

-- | Returns the n^th letter
alphaChr :: Int -> Char
alphaChr i = chr (ord ('a') + i)

-- | "adds" two letters
(<+>) :: Char -> Char -> Char
(<+>) a b = alphaChr x
 where
   x = mod (alphaOrd a + alphaOrd b) 26

-- | "subtracts" two letters
(<->) :: Char -> Char -> Char
(<->) a b = alphaChr x
 where
   x = mod (alphaOrd a - alphaOrd b) 26

-- the next functions present
-- 2 modes of operation for block ciphers : ECB and CBC
-- based on a symmetric encryption function e/d such as "add"

-- | ecb (electronic codebook) encryption with block size of a letter
ecbEncrypt :: Char -> [Char] -> [Char]
ecbEncrypt k m = [x <+> k | x <- m]

-- | ecb (electronic codebook) decryption with a block size of a letter
ecbDecrypt :: Char -> [Char] -> [Char]
ecbDecrypt k c = [x <-> k | x <- c]

-- | cbc (cipherblock chaining) encryption with block size of a letter

-- | needed help with this one for the recursion of adding to a list
cbcEncrypt :: Char   -- ^ public key
           -> Char   -- ^ initialisation vector `iv`
           -> [Char] -- ^ message `m`
           -> [Char]
cbcEncrypt _ _ [] = []
cbcEncrypt k iv (x:xs) = c : cbcEncrypt k c xs
 where
   c = (x <+> iv) <+> k



-- | cbc (cipherblock chaining) decryption with block size of a letter
cbcDecrypt :: Char   -- ^ private key
           -> Char   -- ^ initialisation vector `iv`
           -> [Char] -- ^ message `m`
           -> [Char]
cbcDecrypt _ _ [] = []
cbcDecrypt k iv (x:xs) = p : cbcDecrypt k x xs
 where
   p = (x <-> k) <-> iv
