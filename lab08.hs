{-# OPTIONS_GHC -Wall #-}

module Lab08 where

--  Пакет parsec може бути закритим (hidden),
--  щоб відкрити його потрібно завантажити файл з опцією -package parsec
--  ghci xxxx.hs -package parsec // ghc xxxx.hs -package parsec

import Data.List qualified as L
import Data.Maybe
import Text.ParserCombinators.Parsec qualified as P

data RE
  = Null
  | Term Char
  | Seq RE RE
  | Alt RE RE
  | Rep RE
  | Plus RE
  | Opt RE
  deriving (Eq, Show)

{- IntSet - множина цілих чисел: впорядкований список без повторень
   DTransition - один елемент таблиці переходів детермінованого автомату
   [DTrasition] - таблиця переходів детермінованого автомату
   NTransition - один елемент таблиці переходів недетермінованого автомату
   [NTrasition] - таблиця переходів недетермінованого автомату
     таблиця переходів ([DTrasition]/[NTrasition])- список впорядкований за зростанням і
        в списку немає двох елементів ((i1,c1),r1) i ((i22,c2),r2) з однаковими входами (i1,c1) == (i2,c2)
   DAutomation і DAutomation - детермінований і недетермінований автомати
-}
type IntSet = [Int]

type DTransition = ((Int, Char), Int)

type DAutomation = (Int, IntSet, [DTransition])

type NTransition = ((Int, Maybe Char), IntSet)

type NAutomation = (Int, IntSet, [NTransition])

-- Задача 1 -----------------------------------------
simplify :: RE -> RE
simplify re = case re of
  Seq a b -> Seq (simplify a) (simplify b)
  Alt a b -> Alt (simplify a) (simplify b)
  Rep a -> Rep (simplify a)
  Plus a -> Seq (simplify a) (Rep (simplify a))
  Opt a -> Alt (simplify a) Null
  _ -> re

-- Задача 2 -----------------------------------------
isTerminal :: NAutomation -> Int -> Bool
isTerminal aut s = s `elem` finalStates
  where
    (_, finalStates, _) = aut

isEssential :: NAutomation -> Int -> Bool
isEssential aut s = any isTermFromState transitions || isTerminal aut s
  where
    (_, _, transitions) = aut

    isTermFromState :: NTransition -> Bool
    isTermFromState transition =
      isTerm transition && case transition of
        ((fromState, _), _) -> fromState == s

isTerm :: NTransition -> Bool
isTerm transition = case transition of
  ((_, Just _), _) -> True
  _ -> False

-- Задача 3 -----------------------------------------
transitionsFrom :: NAutomation -> Int -> [NTransition]
transitionsFrom aut s = filter isFromState transitions
  where
    (_, _, transitions) = aut

    isFromState :: NTransition -> Bool
    isFromState transition = case transition of
      ((fromState, _), _) -> fromState == s

-- Задача 4 -----------------------------------------
labels :: [NTransition] -> [Char]
labels trx = L.nub (map getTerm (filter isTerm trx))
  where
    getTerm :: NTransition -> Char
    getTerm transition = case transition of
      ((_, Just term), _) -> term
      ((_, Nothing), _) -> error "well, this is not possible(??) but I hate warnings"

getNTransitions :: NAutomation -> [NTransition]
getNTransitions aut = case aut of
  (_, _, transitions) -> transitions

labelsTest :: NAutomation -> [Char]
labelsTest aut = labels (getNTransitions aut)

-- Задача 5 -----------------------------------------
acceptsDA :: DAutomation -> String -> Bool
acceptsDA daut st = case st of
  [] -> fromState `elem` finalStates
  (currentTerm : restTerms) -> case nextState fromState currentTerm of
    Just nextState' -> acceptsDA (nextState', finalStates, transitions) restTerms
    Nothing -> False
  where
    (fromState, finalStates, transitions) = daut

    nextState :: Int -> Char -> Maybe Int
    nextState state term = lookup (state, term) transitions

-- Задача 6 -----------------------------------------
stStep :: NAutomation -> Int -> Maybe Char -> [Int]
setStep :: NAutomation -> [Int] -> Maybe Char -> [Int]
closure :: NAutomation -> [Int] -> [Int]
stStep naut st mc = L.nub (concatMap snd (filter checkTransition transitions))
  where
    (_, _, transitions) = naut

    checkTransition :: NTransition -> Bool
    checkTransition transition =
      fromState == st && case mc of
        Just term' -> term == Just term'
        Nothing -> term == Nothing
      where
        ((fromState, term), _) = transition

setStep naut bs mc = L.nub (L.sort (concatMap (\st -> stStep naut st mc) bs))

closure naut ss =
  L.nub
    ( L.sort
        ( case newStates of
            [] -> ss
            _ -> closure naut (ss ++ newStates)
        )
    )
  where
    nextStates = setStep naut ss Nothing
    newStates = filter (`notElem` ss) nextStates

-- Задача 7 -----------------------------------------
accepts :: NAutomation -> String -> Bool
accepts aut st = any (`elem` finalStates) canBeReached
  where
    (fromState, finalStates, _) = aut
    startClosure = closure aut [fromState]

    processTerm :: [Int] -> Char -> [Int]
    processTerm states term = closure aut (setStep aut states (Just term))

    canBeReached = foldl processTerm startClosure st

-- Задача 8 -----------------------------------------
makeNDA :: RE -> NAutomation
makeNDA re = (1, [2], L.sort transitionsAll)
  where
    (transitionsAll, _) = make (simplify re) 1 2 3

make :: RE -> Int -> Int -> Int -> ([NTransition], Int)
make re beg fin nxt = case re of
  Null -> (transition, nxt)
    where
      transition = [((beg, Nothing), [fin])]
  Term a -> (transition, nxt)
    where
      transition = [((beg, Just a), [fin])]
  Seq a b -> (transitionA ++ transitionBetween ++ transitionB, nxtB)
    where
      begA = beg
      finA = nxt
      nxtA' = nxt + 2
      (transitionA, nxtA) = make a begA finA nxtA'

      begB = nxt + 1
      finB = fin
      nxtB' = nxtA
      (transitionB, nxtB) = make b begB finB nxtB'

      transitionBetween = [((finA, Nothing), [begB])]
  Alt a b -> (transitionSplit ++ transitionA ++ transitionB ++ transitionsMerge, nxtB)
    where
      begA = nxt
      finA = nxt + 1
      nxtA' = nxt + 4
      (transitionA, nxtA) = make a begA finA nxtA'

      begB = nxt + 2
      finB = nxt + 3
      nxtB' = nxtA
      (transitionB, nxtB) = make b begB finB nxtB'

      transitionSplit = [((beg, Nothing), [begA, begB])]
      transitionsMerge = [((finA, Nothing), [fin]), ((finB, Nothing), [fin])]
  Rep a -> (transitionExitOrFirst ++ transitionExitOrRepeat ++ transitionA, nxtA)
    where
      begA = nxt
      finA = nxt + 1
      nxtA' = nxt + 2
      (transitionA, nxtA) = make a begA finA nxtA'

      transitionExitOrFirst = [((beg, Nothing), [fin, begA])]
      transitionExitOrRepeat = [((finA, Nothing), [fin, begA])]
  Plus a -> make (Seq a (Rep a)) beg fin nxt
  Opt a -> make (Alt a Null) beg fin nxt

-- Задача 9 -----------------------------------------
parseReg :: String -> Maybe RE
parseReg st = case P.parse parser "" st of
  Left _ -> Nothing
  Right regex -> Just regex
  where
    parser = do
      regex <- rexpr
      P.eof
      return regex

rexpr :: P.Parser RE
rexpr = do
  first <- rterm
  rest <-
    P.many termAlt
  return (foldl Alt first rest)
  where
    termAlt = do
      _ <- P.char '|'
      rterm

rterm :: P.Parser RE
rterm = do
  facts <- P.many1 rfact
  return (foldl1 Seq facts)

rfact :: P.Parser RE
rfact = do
  pr <- prime
  processOp pr
  where
    processOp re = do
      res <- opParser re P.<|> return re
      if re == res
        then return res
        else processOp res

opParser :: RE -> P.Parser RE
opParser re =
  op '*' Rep re P.<|> op '+' Plus re P.<|> op '?' Opt re

op :: Char -> (RE -> RE) -> RE -> P.Parser RE
op char function re = do
  _ <- P.char char
  return (function re)

prime :: P.Parser RE
prime = rsymb P.<|> P.between (P.char '(') (P.char ')') rexpr

rsymb :: P.Parser RE
rsymb = do
  char <- P.satisfy (`notElem` "|()*+?")
  return (Term char)

-------------------------------------------------------
-- showRE - Функція може бути корисною при тестуванні
showRE :: RE -> String
showRE (Seq re re') = showRE re ++ showRE re'
showRE (Alt re re') = "(" ++ showRE re ++ "|" ++ showRE re' ++ ")"
showRE (Rep re) = showRE' re ++ "*"
showRE (Plus re) = showRE' re ++ "+"
showRE (Opt re) = showRE' re ++ "?"
showRE re = showRE' re

showRE' :: RE -> String
showRE' Null = ""
showRE' (Term c) = [c]
showRE' (Alt re re') = showRE (Alt re re')
showRE' re = "(" ++ showRE re ++ ")"

--------------------------------------------------------
-- Тестові приклади
reFigureS, re1S, re2S, re3S, re4S, re5S, re6S :: String
reFigureS = "(a|b)*c"
re1S = "(x|y)(1|2)"
re2S = "x'*"
re3S = "(ab|c)*"
re4S = "(a?)a"
re5S = "(ab)?d+"
re6S = "c?*"

reFigure, re1, re2, re3, re4, re5, re6 :: RE
reFigure = Seq (Rep (Alt (Term 'a') (Term 'b'))) (Term 'c')
re1 = Seq (Alt (Term 'x') (Term 'y')) (Alt (Term '1') (Term '2'))
re2 = Seq (Term 'x') (Rep (Term '\''))
re3 = Rep (Alt (Seq (Term 'a') (Term 'b')) (Term 'c'))
re4 = Seq (Opt (Term 'a')) (Term 'a')
re5 = Seq (Opt (Seq (Term 'a') (Term 'b'))) (Plus (Term 'd'))
re6 = Rep (Opt (Term 'c'))

ndaFigure, nda1, nda2, nda3, nda4, nda5, nda6, ndaTest :: NAutomation
da1, da3, da4, da5 :: DAutomation
ndaFigure =
  ( 1,
    [2],
    [ ((1, Nothing), [3, 5]),
      ((3, Nothing), [4]),
      ((4, Just 'c'), [2]),
      ((5, Nothing), [7, 9]),
      ((6, Nothing), [3, 5]),
      ((7, Just 'a'), [8]),
      ((8, Nothing), [6]),
      ((9, Just 'b'), [10]),
      ((10, Nothing), [6])
    ]
  )
nda1 =
  ( 1,
    [2],
    [ ((1, Nothing), [5, 7]),
      ((3, Nothing), [4]),
      ((4, Nothing), [9, 11]),
      ((5, Just 'x'), [6]),
      ((6, Nothing), [3]),
      ((7, Just 'y'), [8]),
      ((8, Nothing), [3]),
      ((9, Just '1'), [10]),
      ((10, Nothing), [2]),
      ((11, Just '2'), [12]),
      ((12, Nothing), [2])
    ]
  )

da1 = (2, [1], [((2, 'x'), 3), ((2, 'y'), 3), ((3, '1'), 1), ((3, '2'), 1)])

nda2 =
  ( 1,
    [2],
    [ ((1, Just 'x'), [3]),
      ((3, Nothing), [4]),
      ((4, Nothing), [2, 5]),
      ((5, Just '\''), [6]),
      ((6, Nothing), [2, 5])
    ]
  )

nda3 =
  ( 1,
    [2],
    [ ((1, Nothing), [2, 3]),
      ((3, Nothing), [5, 7]),
      ((4, Nothing), [2, 3]),
      ((5, Just 'a'), [9]),
      ((6, Nothing), [4]),
      ((7, Just 'c'), [8]),
      ((8, Nothing), [4]),
      ((9, Nothing), [10]),
      ((10, Just 'b'), [6])
    ]
  )

da3 = (1, [1], [((1, 'a'), 2), ((1, 'c'), 1), ((2, 'b'), 1)])

nda4 =
  ( 1,
    [2],
    [ ((1, Nothing), [5, 7]),
      ((3, Nothing), [4]),
      ((4, Just 'a'), [2]),
      ((5, Just 'a'), [6]),
      ((6, Nothing), [3]),
      ((7, Nothing), [8]),
      ((8, Nothing), [3])
    ]
  )

da4 = (3, [1, 2], [((2, 'a'), 1), ((3, 'a'), 2)])

nda5 =
  ( 1,
    [2],
    [ ((1, Nothing), [5, 7]),
      ((3, Nothing), [4]),
      ((4, Just 'd'), [11]),
      ((5, Just 'a'), [9]),
      ((6, Nothing), [3]),
      ((7, Nothing), [8]),
      ((8, Nothing), [3]),
      ((9, Nothing), [10]),
      ((10, Just 'b'), [6]),
      ((11, Nothing), [12]),
      ((12, Nothing), [2, 13]),
      ((13, Just 'd'), [14]),
      ((14, Nothing), [2, 13])
    ]
  )

da5 = (3, [1], [((1, 'd'), 1), ((2, 'd'), 1), ((3, 'a'), 4), ((3, 'd'), 1), ((4, 'b'), 2)])

nda6 =
  ( 1,
    [2],
    [ ((1, Nothing), [2, 3]),
      ((3, Nothing), [5, 7]),
      ((4, Nothing), [2, 3]),
      ((5, Just 'c'), [6]),
      ((6, Nothing), [4]),
      ((7, Nothing), [8]),
      ((8, Nothing), [4])
    ]
  )

ndaTest =
  ( 1,
    [1],
    [ ((1, Nothing), [4]),
      ((1, Just 'a'), [2]),
      ((1, Just 'b'), [3]),
      ((2, Nothing), [3]),
      ((3, Nothing), [5]),
      ((3, Just 'a'), [4]),
      ((4, Nothing), [1, 4]),
      ((5, Nothing), [2, 4])
    ]
  )
