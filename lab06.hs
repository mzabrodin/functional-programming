{-# OPTIONS_GHC -Wall #-}

module Lab06 where

import Data.Char (isUpper)
import Data.List

type Grammar = [Production] -- КВ-граматика

type Production = (Char, String) -- Правило виводу

type Predict = [(Char, String)] -- Прогнозуюча таблиця

type Control = [((Char, Char), Int)] -- Управляюча таблиця

-- Задача 1 ------------------------------------
addOne :: String -> Char -> String
addOne st c
  | c `elem` st = st
  | otherwise = sort (c : st)

addAll :: String -> String -> String
addAll st wd = foldl addOne st wd

addWithout :: String -> String -> String
addWithout st wd = addAll st (filter (/= '$') wd)

inter :: String -> String -> String
inter st1 st2 = [char | char <- st1, char `elem` st2]

-- Задача 2 ------------------------------------
tkPredict :: Predict -> Char -> String
tkPredict pt n = case lookup n pt of
  Just set -> set
  Nothing -> ""

upPredict :: Predict -> Char -> String -> Predict
upPredict pt n st =
  if tkPredict pt n == ""
    then sortOn fst ((n, st) : pt)
    else map (\(key, value) -> if key == n then (key, st) else (key, value)) pt

-- Задача 3 ------------------------------------
parse :: Grammar -> Control -> String -> Maybe [Int]
parse gr ctl word = doStep (word ++ "$") (startSymbol : "$") (Just [])
  where
    startSymbol = fst (head gr)
    doStep input stack result
      | result == Nothing = Nothing
      | input == "$" && stack == "$" = result
      | otherwise = case step gr ctl (input, stack, result) of
          (newInput, newStack, newResult) -> doStep newInput newStack newResult

step ::
  Grammar ->
  Control ->
  (String, String, Maybe [Int]) ->
  (String, String, Maybe [Int])
step gr ctl (input, stack, result) = case result of
  Nothing -> (input, stack, Nothing)
  Just rules ->
    if null input || null stack
      then (input, stack, Nothing)
      else
        if isTerminal topStack
          then
            if topStack == topInput
              then (restInput, restStack, Just rules)
              else (input, stack, Nothing)
          else case lookup (topStack, topInput) ctl of
            Just newRule -> (input, rightProduction newRule ++ restStack, Just (rules ++ [newRule]))
            Nothing -> (input, stack, Nothing)
  where
    topStack = head stack
    topInput = head input
    restStack = tail stack
    restInput = tail input

    rightProduction :: Int -> String
    rightProduction idx = snd (gr !! idx)

isTerminal :: Char -> Bool
isTerminal char = not (isUpper char)

-- Задача 4 ------------------------------------
first :: Predict -> String -> String
first pFst st
  | null st = "$"
  | isTerminal topSt = [topSt]
  | '$' `elem` firstTopSt = addAll (filter (/= '$') firstTopSt) (first pFst restSt)
  | otherwise = firstTopSt
  where
    topSt = head st
    restSt = tail st
    firstTopSt = tkPredict pFst topSt

-- Задача 5 ------------------------------------
buildingControl :: Grammar -> Predict -> Predict -> Control
buildingControl gr pFst pNxt = sortOn fst (concatMap buildRule (zip [0 ..] gr))
  where
    buildRule (index, (nonTerm, rightProduction)) = firsts ++ follows
      where
        firstRightProduction = first pFst rightProduction
        terms = addWithout "" firstRightProduction
        firsts = [((nonTerm, term), index) | term <- terms]
        follows = if '$' `elem` firstRightProduction then [((nonTerm, term), index) | term <- tkPredict pNxt nonTerm] else []

-- Задача 6 ------------------------------------
testingLL1 :: Grammar -> Predict -> Predict -> Bool
testingLL1 gr pFst pNxt = all (\(nonTerm, rls) -> testFst (map (first pFst) rls) && testFollow (tkPredict pNxt nonTerm) (map (first pFst) rls)) (fromGrammar gr)

fromGrammar :: Grammar -> [(Char, [String])]
fromGrammar gr = [(nonTerm, [rightProduction | (nt, rightProduction) <- gr, nt == nonTerm]) | nonTerm <- uniqueNonTerms]
  where
    uniqueNonTerms = nub [nonTerm | (nonTerm, _) <- gr]

testFst :: [String] -> Bool
testFst rls = all (\(set1, set2) -> null (inter set1 set2)) [(a, b) | (a : rest) <- tails rls, b <- rest]

testFollow :: String -> [String] -> Bool
testFollow fs rls
  | any ('$' `elem`) rls =
      all (\set -> null (inter fs set)) [set | set <- rls, '$' `notElem` set]
  | otherwise = True

-- Задача 7 ------------------------------------
buildFst :: Grammar -> Predict
buildFst gr = until isStable improve []
  where
    isStable pFst = evalFst gr pFst == pFst
    improve pFst = evalFst gr pFst

evalFst :: Grammar -> Predict -> Predict
evalFst gr pFst = foldl extandFst pFst gr

extandFst :: Predict -> Production -> Predict
extandFst pFst (n, rul)
  | null existing = sortOn fst ((n, firsts) : rest)
  | otherwise = map (\(key, value) -> if key == n then (key, addAll value firsts) else (key, value)) pFst
  where
    existing = tkPredict pFst n
    firsts = first pFst rul
    rest = filter (\(key, _) -> key /= n) pFst

-- Задача 8 ------------------------------------
buildNxt :: Grammar -> Predict -> Predict
buildNxt gr pFst = until isStable improve startPredict
  where
    startSymbol = fst (head gr)
    startPredict = [(nonTerm, if nonTerm == startSymbol then "$" else "") | nonTerm <- nonTerms gr]
    tails = nontermTails gr
    isStable pNxt = evalNxt tails pFst pNxt == pNxt
    improve pNxt = evalNxt tails pFst pNxt

nonTerms :: Grammar -> [Char]
nonTerms gr = sort (nub [nonTerm | (nonTerm, _) <- gr])

nontermTails :: Grammar -> [(Char, String)]
nontermTails gr = concatMap createTails gr
  where
    createTails (nonTerm, rightProduction) =
      [ (nonTerm, nontermWithTail)
        | pos <- [0 .. length rightProduction - 1],
          let char = rightProduction !! pos,
          isUpper char,
          let nontermWithTail = char : drop (pos + 1) rightProduction
      ]

evalNxt :: [(Char, String)] -> Predict -> Predict -> Predict
evalNxt tails pFst pNxt = groupAndMerge (foldl oneStep pNxt tails)
  where
    oneStep newPNxt (nonTerm, nonTermWithTail) = extandNxtOne pFst nonTerm newPNxt nonTermWithTail
    groupAndMerge pt = [(nonTerm, sort (nub (concat termSets))) | (nonTerm, termSets) <- groupedByNonTerm]
      where
        uniqueNonTerms = nub [nonTerm | (nonTerm, _) <- pt]
        groupedByNonTerm = [(nonTerm, [terms | (nt, terms) <- pt, nt == nonTerm]) | nonTerm <- uniqueNonTerms]

extandNxtOne :: Predict -> Char -> Predict -> String -> Predict
extandNxtOne pFst n pNxt str = case str of
  "" -> pNxt
  (m : st)
    | not (isUpper m) -> pNxt
    | '$' `elem` firsts -> upPredict pNxt m newTermsWithFollow
    | otherwise -> upPredict pNxt m newTermsWithoutFollow
    where
      firsts = first pFst st
      currentTerms = tkPredict pNxt m
      leftFollow = tkPredict pNxt n
      newTermsWithoutFollow = addAll currentTerms (addWithout "" firsts)
      newTermsWithFollow = addAll newTermsWithoutFollow leftFollow

---------------------Тестові дані ---------------------------

gr0, gr1, gr2, gr3, gr4, gr5 :: Grammar
--  LL(1)-граматики
gr0 = [('S', "aAS"), ('S', "b"), ('A', "a"), ('A', "bSA")]
gr1 = [('S', "TV"), ('T', "d"), ('T', "(S)"), ('V', "+TV"), ('V', "-TV"), ('V', "")]
gr2 =
  [ ('E', "TU"),
    ('U', ""),
    ('U', "+TU"),
    ('U', "-TU"),
    ('T', "FV"),
    ('V', ""),
    ('V', "*FV"),
    ('V', "%FV"),
    ('V', "/FV"),
    ('F', "d"),
    ('F', "(E)")
  ]
-- не LL(1)-граматики
gr3 = [('S', "aAS"), ('S', "a"), ('A', "SbA"), ('A', "ba"), ('S', "")]
gr4 = [('E', "E+T"), ('E', "T"), ('T', "T*F"), ('T', "F"), ('F', "d"), ('F', "(E)")]
gr5 =
  [ ('E', "E+T"),
    ('E', "E-T"),
    ('E', "T"),
    ('T', "T*F"),
    ('T', "T%F"),
    ('T', "T/F"),
    ('T', "F"),
    ('F', "d"),
    ('F', "(E)")
  ]

-- прогнозуючі таблиці початкових терміналів Fst
pFst0, pFst1, pFst2, pFst3, pFst4, pFst5 :: Predict
pFst0 = [('A', "ab"), ('S', "ab")]
pFst1 = [('S', "(d"), ('T', "(d"), ('V', "$+-")]
pFst2 = [('E', "(d"), ('F', "(d"), ('T', "(d"), ('U', "$+-"), ('V', "$%*/")]
pFst3 = [('A', "ab"), ('S', "$a")]
pFst4 = [('E', "(d"), ('F', "(d"), ('T', "(d")]
pFst5 = [('E', "(d"), ('F', "(d"), ('T', "(d")]

-- прогнозуючі таблиці наступних терміналів Nxt
pNxt0, pNxt1, pNxt2, pNxt3, pNxt4, pNxt5 :: Predict
pNxt0 = [('A', "ab"), ('S', "$ab")]
pNxt1 = [('S', "$)"), ('T', "$)+-"), ('V', "$)")]
pNxt2 = [('E', "$)"), ('F', "$%)*+-/"), ('T', "$)+-"), ('U', "$)"), ('V', "$)+-")]
pNxt3 = [('A', "$ab"), ('S', "$b")]
pNxt4 = [('E', "$)+"), ('F', "$)*+"), ('T', "$)*+")]
pNxt5 = [('E', "$)+-"), ('F', "$%)*+-/"), ('T', "$%)*+-/")]

-- управляючі таблиці
ctl0, ctl1, ctl2 :: Control
ctl0 = [(('A', 'a'), 2), (('A', 'b'), 3), (('S', 'a'), 0), (('S', 'b'), 1)]
ctl1 =
  [ (('S', '('), 0),
    (('S', 'd'), 0),
    (('T', '('), 2),
    (('T', 'd'), 1),
    (('V', '$'), 5),
    (('V', ')'), 5),
    (('V', '+'), 3),
    (('V', '-'), 4)
  ]
ctl2 =
  [ (('E', '('), 0),
    (('E', 'd'), 0),
    (('F', '('), 10),
    (('F', 'd'), 9),
    (('T', '('), 4),
    (('T', 'd'), 4),
    (('U', '$'), 1),
    (('U', ')'), 1),
    (('U', '+'), 2),
    (('U', '-'), 3),
    (('V', '$'), 5),
    (('V', '%'), 7),
    (('V', ')'), 5),
    (('V', '*'), 6),
    (('V', '+'), 5),
    (('V', '-'), 5),
    (('V', '/'), 8)
  ]
