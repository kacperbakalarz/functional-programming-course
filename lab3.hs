{-# OPTIONS_GHC -Wall #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}


import Data.List (sort)
import Prelude hiding ((.))

add1,add2,add3 :: Num a => a -> a -> a
add1 = \x -> \y -> x+y
add2 x = \y -> x + y
add3 x y = x + y
add4 = \x -> \y  -> \z -> x+y+z


lambdaTimesTwo :: Integer -> Integer
lambdaTimesTwo = \x -> x*2

lambdaToPowerTwo :: Integer -> Integer
lambdaToPowerTwo = \x -> x^2

lambdaTwoToPower :: Integer -> Integer
lambdaTwoToPower = \x -> 2^x


applyTwice :: (t -> t) -> t -> t
applyTwice f x = f (f x)

applyN :: (Ord t1, Num t1) => t1 -> (t2 -> t2) -> t2 -> t2
applyN n f x
    | n <= 0 = x
    | otherwise = f(applyN (n-1) f x)


sumWith :: Num a => (a -> a) -> [a] -> a
sumWith _ []     = 0
sumWith f (x:xs) = f x + sumWith f xs

(.) :: (b -> c) -> (a -> b) -> a -> c
(f . g) x = f (g x)

sortDesc' :: Ord a => [a] -> [a]
sortDesc' = reverse . sort          

sortDesc2 :: Ord a => [a] -> [a]
sortDesc2 xs = reverse (sort xs)

myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr _ z []     = z
myFoldr f z (x:xs) = f x (myFoldr f z xs)

myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl _ acc []     = acc
myFoldl f acc (x:xs) = myFoldl f (f acc x) xs
