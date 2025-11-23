{-# OPTIONS_GHC -Wall #-}

module Lab09 where

--  Пакет parsec може бути закритим (hidden),
--  щоб відкрити його потрібно завантажити файл з опцією -package parsec
--  ghci xxxx.hs -package parsec // ghc xxxx.hs -package parsec

import Data.Char
import Data.List
import Text.ParserCombinators.Parsec

data Recur
  = Zero
  | Succ
  | Sel Int Int
  | Super Recur [Recur]
  | Prim Recur Recur
  | Mini Recur Int
  | Name String
  deriving (Show, Eq)

type System = [(String, Recur)]

-- Задача 1 ------------------------------------
isNumbConst :: System -> Recur -> Bool
isNumbConst syst f = case f of
  Zero -> True
  Super Succ [f'] -> isNumbConst syst f'
  Name func -> lookupName syst func (\f' -> isNumbConst syst f') False
  _ -> False

lookupName :: System -> String -> (Recur -> a) -> a -> a
lookupName syst name onJust onNothing = case lookup name syst of
  Just f' -> onJust f'
  Nothing -> onNothing

isNumbCons :: System -> Recur -> Bool
isNumbCons = isNumbConst -- just in case of typo in the task description

-- Задача 2 ------------------------------------
evRank :: System -> Recur -> Int
evRank syst f = case f of
  Sel n _ -> n
  Super _ [] -> 0
  Super _ gn -> evRank syst (head gn)
  Prim _ h -> evRank syst h - 1
  Mini g _ -> evRank syst g - 1
  Name func -> lookupName syst func (\f' -> evRank syst f') 0
  _ -> 1

-- Задача 3 ------------------------------------
isNames :: System -> Bool
isNames syst
  | null syst = True
  | length names /= length (nub names) = False
  | otherwise = isAlreadyDefined syst []
  where
    names = map fst syst

    isAlreadyDefined :: System -> [String] -> Bool
    isAlreadyDefined syst definedNames =
      case syst of
        [] -> True
        ((name, recur) : restRecur) -> all (`elem` definedNames) usedNamesBefore && isAlreadyDefined restRecur (name : definedNames)
          where
            usedNamesBefore = usedNames recur

usedNames :: Recur -> [String]
usedNames recur = case recur of
  Super g gn -> usedNames g ++ concatMap usedNames gn
  Prim g h -> usedNames g ++ usedNames h
  Mini g _ -> usedNames g
  Name func -> [func]
  _ -> []

-- Задача 4 ------------------------------------
isRecur :: System -> Recur -> Bool
isRecur syst f = case f of
  Sel n k -> 1 <= n && 1 <= k && k <= n
  Super g gn -> rankGAndNEq && rankGnEq && isRecurG && areRecurGn
    where
      rankG = evRank syst g

      rankGAndNEq = rankG == length gn
      rankGnEq = case map (evRank syst) gn of
        [] -> True
        (rank : rest) -> all (== rank) rest

      isRecurG = isRecur syst g
      areRecurGn = all (isRecur syst) gn
  Prim g h -> isRecurG && isRecurH && rankCondition
    where
      isRecurG = isRecur syst g
      isRecurH = isRecur syst h

      rankG = evRank syst g
      rankH = evRank syst h

      rankCondition = (rankH > 2 && rankG == rankH - 2) || (rankH == 2 && rankG == 1 && isNumbConst syst g)
  Mini g t -> isRecurG && rankG > 1 && t >= 0
    where
      isRecurG = isRecur syst g
      rankG = evRank syst g
  Name func -> lookupName syst func (\f' -> isRecur syst f') False
  _ -> True

-- Задача 5 ------------------------------------
eval :: System -> Recur -> [Int] -> Int
eval syst f vl = case f of
  Zero -> 0
  Succ -> head vl + 1
  Sel _ k -> vl !! (k - 1)
  Super g gn -> eval syst g (map (\gi -> eval syst gi vl) gn)
  Prim g h -> case y of
    0 -> eval syst g args
    _ -> eval syst h (args ++ newArgs)
    where
      y = last vl
      args = init vl
      counter = y - 1
      newArgs = [counter, eval syst f (args ++ [counter])]
  Mini g t -> getMin 0
    where
      getMin min
        | min > t = 0
        | eval syst g (vl ++ [min]) == 0 = min
        | otherwise = getMin (min + 1)
  Name name -> lookupName syst name (\f' -> eval syst f' vl) 0

-- Задача 6 ------------------------------------
evalPart :: System -> Recur -> [Int] -> Maybe Int
evalPart syst f vl = case f of
  Succ -> if null vl then Nothing else Just (head vl + 1)
  Sel _ k -> if k > 0 && k - 1 < length vl then Just (vl !! (k - 1)) else Nothing
  Super g gn -> case mapM (\gi -> evalPart syst gi vl) gn of
    Just args -> evalPart syst g args
    Nothing -> Nothing
  Prim g h ->
    if null vl
      then Nothing
      else case y of
        0 -> evalPart syst g args
        _ -> case newArgsRight of
          Just smth -> evalPart syst h (args ++ newArgs)
            where
              newArgs = [counter, smth]
          Nothing -> Nothing
    where
      y = last vl
      args = init vl
      counter = y - 1
      newArgsRight = evalPart syst f (args ++ [counter])
  Mini g t -> getPartMin 0
    where
      getPartMin min =
        if min > t
          then Nothing
          else case evalPart syst g (vl ++ [min]) of
            Nothing -> Nothing
            Just 0 -> Just min
            Just _ -> getPartMin (min + 1)
  Name name -> lookupName syst name (\f' -> evalPart syst f' vl) Nothing
  _ -> Just (eval syst f vl)

-- Задача 7 ------------------------------------
parseRec :: String -> Maybe System
parseRec str = case parse systemP "" spacelessStr of
  Left _ -> Nothing
  Right s -> Just s
  where
    spacelessStr = filter (\ch -> not (isSpace ch)) str

integerP :: Parser Int
integerP = read <$> many1 digit

letterP :: Parser Char
letterP = satisfy (\ch -> ('a' <= ch && ch <= 'w') || ('A' <= ch && ch <= 'W'))

idenP :: Parser String
idenP = do
  first <- letterP
  rest <- many (digit <|> letterP)
  return (first : rest)

recurP :: Parser Recur
recurP = superP <|> primP <|> miniP <|> baseP

baseP :: Parser Recur
baseP =
  try (string "a1" >> notFollowedBy (letterP <|> digit) >> return Succ)
    <|> try (string "z1" >> notFollowedBy (letterP <|> digit) >> return Zero)
    <|> try
      ( do
          _ <- char 's'
          n <- digit
          k <- digit
          _ <- notFollowedBy (letterP <|> digit)
          return (Sel (read [n]) (read [k]))
      )
    <|> (Name <$> idenP)

superP :: Parser Recur
superP = do
  _ <- char '('
  g <- recurP
  _ <- char ':'
  gn <- sepBy1 recurP (char ',')
  _ <- char ')'
  return (Super g gn)

primP :: Parser Recur
primP = do
  _ <- char '['
  g <- recurP
  _ <- char ','
  h <- recurP
  _ <- char ']'
  return (Prim g h)

miniP :: Parser Recur
miniP = do
  _ <- char '{'
  g <- recurP
  _ <- char ','
  t <- integerP
  _ <- char '}'
  return (Mini g t)

systemP :: Parser System
systemP = many defP <* eof
  where
    defP = do
      nm <- idenP
      _ <- char '='
      r <- recurP
      _ <- char ';'
      return (nm, r)

---------------------Тестові дані -  -------
syst1, syst2 :: System
syst1 =
  [ ("const0", Zero),
    ("const0v2", Super Zero [Sel 2 1]),
    ("const0v3", Super Zero [Sel 3 1]),
    ("const1v2", Super Succ [Super Zero [Sel 2 1]]),
    ("const2", Super Succ [Super Succ [Zero]]),
    ("addition", Prim (Sel 1 1) (Super Succ [Sel 3 3])),
    ("multiplication", Prim Zero (Super (Name "addition") [Sel 3 3, Sel 3 1])),
    ("notSignum", Prim (Super Succ [Zero]) (Super Zero [Sel 2 1])),
    ("subtract1", Prim Zero (Sel 2 1)),
    ("subtraction", Prim (Sel 1 1) (Super (Name "subtract1") [Sel 3 3])),
    ("subtractionRev", Super (Name "subtraction") [Sel 2 2, Sel 2 1]),
    ("subtractionAbs", Super (Name "addition") [Name "subtraction", Name "subtractionRev"]),
    ("subtractionAbs3", Super (Name "subtractionAbs") [Sel 3 1, Super (Name "addition") [Sel 3 2, Sel 3 3]]),
    ("subtractionPart", Mini (Name "subtractionAbs3") 100)
  ]
syst2 =
  [ ("f1", Super Succ [Zero]),
    ("f2", Super Succ [Name "f2"])
  ]

sysStr1, sysStr2 :: String
sysStr1 =
  " const0 = z1; const0v2  = (z1 : s21); const0v3 = (z1:s31);\n\
  \  const1v2 = (a1 : (z1 : s21));  \n\
  \  const2= (a1:(a1:z1)); addition = [s11, (a1:s33)] ;\n\
  \  multiplication = [z1 , (addition: s33,s31)]; \n\
  \  notSignum = [(a1:z1),(z1:s21)];\n\
  \  subtract1 = [z1,s21]; subtraction = [s11, (subtract1:s33)];\n\
  \  subtractionRev = (subtraction : s22, s21);\n\
  \  subtractionAbs = (addition: subtraction, subtractionRev); \n\
  \  subtractionAbs3=(subtractionAbs:s31, (addition:s32,s33))  ;\n \
  \ subtractionPart = {subtractionAbs3, 100 };"
sysStr2 = " f1 = (a1:z1); f2 = (a1, f2);"
