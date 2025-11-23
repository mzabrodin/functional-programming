{-# OPTIONS_GHC -Wall #-}

module Lab03 where

-- Задача 1 -----------------------------------------
sumPower3 :: Integer -> Integer
sumPower3 n = sum [3 ^ i | i <- [1 .. n]]

-- Задача 2 ---------------------------------------
triangle :: [Integer]
triangle = scanl1 (+) [1 ..]

-- Задача 3 -----------------------------------------
myButLast :: [Int] -> Int
myButLast xs = case xs of
  [] -> 0
  [_] -> 0
  [x, _] -> x
  (_ : ys) -> myButLast ys

-- Задача 4 -----------------------------------------
all35 :: Int -> [Int]
all35 n = [m | m <- [1 .. (n - 1)], (m `mod` 3 == 0) && (m `mod` 5 == 0)]

-- Задача 5 -----------------------------------------
phi :: Int -> Int
phi n = case n of
  1 -> 1
  _ -> length [m | m <- [1 .. (n - 1)], gcd n m == 1]

-- Задача 6 -----------------------------------------
maxSuf :: [Int] -> Int
maxSuf xs = case xs of
  [] -> 0
  _ -> maximum (scanr1 (+) xs)

-- Задача 7 -----------------------------------------
lastTail :: String -> String
lastTail xs = case xs of
  [] -> []
  _ -> max xs (lastTail (tail xs))

-- Задача 8 -----------------------------------------
indexes :: [Int] -> [Int] -> [Int]
indexes xs ys = case xs of
  [] -> [0 .. (length ys)]
  _ -> case ys of
    [] -> []
    _ ->
      if take (length xs) ys == xs
        then 0 : map (+ 1) (indexes xs (tail ys))
        else map (+ 1) (indexes xs (tail ys))
