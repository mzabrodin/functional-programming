{-# OPTIONS_GHC -Wall #-}

module Lab01 where

-- Задача 1 -----------------------------------------
lengthMy :: [Int] -> Int
lengthMy xs =
  if null xs
    then 0
    else 1 + (lengthMy (tail xs))

-- Задача 2 -----------------------------------------
listSum :: [Int] -> [Int] -> [Int]
listSum xs ys =
  if null xs
    then ys
    else
      if null ys
        then xs
        else (head xs + head ys) : listSum (tail xs) (tail ys)

-- Задача 3 -----------------------------------------
greatMy :: [Int] -> Int -> Int
greatMy xs v =
  if null xs
    then 0
    else
      if (head xs) > v
        then 1 + greatMy (tail xs) v
        else greatMy (tail xs) v

-- Задача 4 -----------------------------------------
elemMy :: Int -> [Int] -> Bool
elemMy x xs =
  if null xs
    then False
    else
      if x == (head xs)
        then True
        else elemMy x (tail xs)

-- Задача 5 -----------------------------------------
allMy :: [Bool] -> Bool
allMy xs =
  if null xs
    then True
    else
      if not (head xs)
        then False
        else allMy (tail xs)
