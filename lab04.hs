{-# OPTIONS_GHC -Wall #-}

module Lab04 where

type Algorithm = [Substitution]

type Substitution = (String, String, Bool)

type ConfigA = (Bool, Int, String)

data Command = Z Int | S Int | T Int Int | J Int Int Int deriving (Show, Eq)

type Program = [Command]

type ConfigС = (Int, Int, [Int])

-- Задача 1 ------------------------------------`
isPrefix :: String -> String -> Bool
isPrefix bs xs
  | null bs = True
  | null xs = False
  | otherwise = head bs == head xs && isPrefix (tail bs) (tail xs)

-- Задача 2 ------------------------------------
substitute :: Substitution -> Int -> String -> String
substitute sub i w
  | old `isPrefix` suffix = prefix ++ new ++ suffix'
  | otherwise = w
  where
    (old, new, _) = sub
    prefix = take i w
    suffix = drop i w
    suffix' = drop (length old) suffix

-- Задача 3------------------------------------
findPosition :: String -> Substitution -> [(Substitution, Int)]
findPosition w sub = [(sub, i) | i <- [0 .. (length w - length old)], old `isPrefix` suffix i]
  where
    (old, _, _) = sub
    suffix i = drop i w

-- Задача 4 ------------------------------------
findAll :: Algorithm -> String -> [(Substitution, Int)]
findAll algo w = concatMap (findPosition w) algo

-- Задача 5 ------------------------------------
stepA :: Algorithm -> ConfigA -> ConfigA
stepA algo (bt, st, word)
  | not bt = endConfig
  | null position = endConfig
  | final = (False, st + 1, newWord)
  | otherwise = (True, st + 1, newWord)
  where
    endConfig = (False, st, word)
    position = findAll algo word
    (sub, i) = head position
    (_, _, final) = sub
    newWord = substitute sub i word

-- Задача 6 ------------------------------------
evalA :: Algorithm -> Int -> String -> Maybe String
evalA algo m word
  | not btEnd = Just wordEnd
  | otherwise = Nothing
  where
    startConfig = (not (null (findAll algo word)), 0, word)
    done (bt, st, _) = not bt || st >= m

    step (bt, st, w)
      | st >= m = (bt, st, w)
      | otherwise = stepA algo (bt, st, w)

    (btEnd, _, wordEnd) = until done step startConfig

-- Задача 7 ------------------------------------
maximReg :: Program -> Int
maximReg pr = maximum [register | command <- pr, register <- registers command]
  where
    registers (Z x) = [x]
    registers (S x) = [x]
    registers (T x y) = [x, y]
    registers (J x y _) = [x, y]

-- Задача 8 ------------------------------------
ini :: Program -> [Int] -> [Int]
ini pr ir = take (maximReg pr) ir ++ [if i < length ir then ir !! i else 0 | i <- [length ir .. (maximReg pr - 1)]]

upd :: [Int] -> Int -> Int -> [Int]
upd reg r v = prefix ++ [v] ++ suffix
  where
    prefix = take r reg
    suffix = drop (r + 1) reg

-- Задача 9 ------------------------------------
stepC :: Program -> ConfigС -> ConfigС
stepC pr (nm, st, rg)
  | nm > length pr = (nm, st, rg)
  | otherwise =
      case pr !! (nm - 1) of
        Z x -> (nm + 1, st + 1, zero x)
        S x -> (nm + 1, st + 1, add1 x)
        T x y -> (nm + 1, st + 1, copy x y)
        J x y z ->
          if equals x y
            then (z, st + 1, rg)
            else (nm + 1, st + 1, rg)
  where
    zero x = upd rg (x - 1) 0
    add1 x = upd rg (x - 1) ((rg !! (x - 1)) + 1)
    copy x y = upd rg (y - 1) (rg !! (x - 1))
    equals x y = rg !! (x - 1) == rg !! (y - 1)

-- Задача 10 ------------------------------------
evalC :: Program -> Int -> [Int] -> Maybe Int
evalC pr mx ir
  | nmEnd > length pr = Just result
  | otherwise = Nothing
  where
    startConfig = (1, 0, ini pr ir)
    done (nm, st, _) = nm > length pr || st >= mx

    step (nm, st, rg)
      | st >= mx = (nm, st, rg)
      | otherwise = stepC pr (nm, st, rg)

    (nmEnd, _, rgEnd) = until done step startConfig
    result = head rgEnd

---------------------Тестові дані - Нормальні алгоритми Маркова ---------------------------
clearBeginOne, addEnd, reverse, multiply :: Algorithm
-- стирає перший символ вхідного слова (алфавіт {a,b})
clearBeginOne =
  [ ("ca", "", True),
    ("cb", "", True),
    ("", "c", False)
  ]
-- дописує abb в кінець вхідного слова (алфавіт {a,b})
addEnd =
  [ ("ca", "ac", False),
    ("cb", "bc", False),
    ("c", "abb", True),
    ("", "c", False)
  ]
-- зеркальне відображення вхідного слова (алфавіт {a,b})
reverse =
  [ ("cc", "d", False),
    ("dc", "d", False),
    ("da", "ad", False),
    ("db", "bd", False),
    ("d", "", True),
    ("caa", "aca", False),
    ("cab", "bca", False),
    ("cba", "acb", False),
    ("cbb", "bcb", False),
    ("", "c", False)
  ]
-- добуток натуральних чисел
--  multiply ("|||#||") = "||||||"  3*2 = 6
multiply =
  [ ("a|", "|ba", False),
    ("a", "", False),
    ("b|", "|b", False),
    ("|#", "#a", False),
    ("#", "c", False),
    ("c|", "c", False),
    ("cb", "|c", False),
    ("c", "", True)
  ]

---------------------Тестові дані - Програми МНР ---------------------------
notSignum, addition, subtraction :: Program
-- функція notSignum x
notSignum = [Z 2, J 1 2 5, Z 1, J 1 1 6, S 1]
-- функція додавання  addition x y = x+y
addition = [Z 3, J 3 2 6, S 1, S 3, J 1 1 2]
-- функція віднімання subtraction x y = x-y, визначена для x>=y
subtraction = [Z 3, J 1 2 6, S 2, S 3, J 1 1 2, T 3 1]
