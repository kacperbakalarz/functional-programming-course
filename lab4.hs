{-# OPTIONS_GHC -Wall #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}

data Light = Red | Yellow | Green
  deriving Show

action :: Light -> String
action Red    = "stop"     
action Yellow = "wait"
action Green  = "go"

data Day = Mon | Tue | Wed | Thu | Fri | Sat | Sun
  deriving Show

isWeekend :: Day -> Bool
isWeekend Sat = True
isWeekend Sun = True
isWeekend _   = False

-- (radius, angle)
type Polar = (Double, Double)
-- (x, y)
type Cartesian = (Double, Double)

toCartesian :: Polar -> Cartesian
toCartesian (r, phi) = (r * cos phi, r * sin phi)

-- (name, surname, city)
type Employee = (String, String, String)

describe :: Employee -> String
describe (n, s, c) = n ++ " " ++ s ++ " from " ++ c

data List a = Nil | Cons a (List a)
  deriving Show

len :: List a -> Int
len Nil         = 0
len (Cons _ xs) = 1 + len xs

sumList :: Num a => List a -> a
sumList Nil         = 0
sumList (Cons x xs) = x + sumList xs