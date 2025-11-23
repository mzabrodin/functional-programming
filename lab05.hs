{-# OPTIONS_GHC -Wall #-}

module Lab05 where

type Grammar = [Production]

type Production = (Char, String)

-- Граматика - список продукцій.
--   нетермінал першої - початковий

-- Лівосторонній вивід - послідовність слів  [String] з іншого боку
--     послідовність номерів правил, які при цьому застосовувались [Int]
type DerivationS = [String]

type DerivationR = [Int]

-- Задача 1 -----------------------------------------
isGrammar :: Grammar -> Bool
isGrammar gr = all isValidProduction gr && length gr == length (set gr)

isValidNonTerm :: Char -> Bool
isValidNonTerm nonTerm = nonTerm >= 'A' && nonTerm <= 'Z'

isValidRightProduction :: String -> Bool
isValidRightProduction rightProduction = '$' `notElem` rightProduction

isValidProduction :: Production -> Bool
isValidProduction rule = isValidNonTerm nonTerm && isValidRightProduction rightProduction
  where
    (nonTerm, rightProduction) = rule

-- Задача 2.a ---------------------------------------
allTerm :: Grammar -> String
allTerm gr = set [term | (_, rightProduction) <- gr, term <- rightProduction, isTerm term]

isTerm :: Char -> Bool
isTerm term = not (isValidNonTerm term) && term /= '$'

set :: (Eq a) => [a] -> [a]
set list = case list of
  [] -> []
  (x : xs) -> x : set (filter (/= x) xs)

-- Задача 2.b ---------------------------------------
allNotT :: Grammar -> String
allNotT gr = set (leftTerms ++ rightTerms)
  where
    leftTerms = [leftTerm | (leftTerm, _) <- gr, isValidNonTerm leftTerm]
    rightTerms = [rightTerm | rule <- gr, rightTerm <- snd rule, isValidNonTerm rightTerm]

-- Задача 2.c ---------------------------------------
newMinN :: Grammar -> Char
newMinN gr = head [newNonTerm | newNonTerm <- ['A' .. 'Z'], newNonTerm `notElem` usedTerms]
  where
    usedTerms = allNotT gr

-- Задача 3.a -----------------------------------------
buildGen :: Grammar -> String
buildGen gr = loopForGen ""
  where
    loopForGen current
      | next == current = current
      | otherwise = loopForGen next
      where
        next = set ([nonTerm | (nonTerm, rightProduction) <- gr, all (\char -> char `elem` current || isTerm char) rightProduction, isValidNonTerm nonTerm] ++ current)

-- Задача 3.b -----------------------------------------
buildAcc :: Grammar -> String
buildAcc gr
  | null gr = ""
  | otherwise = loopForAcc [result]
  where
    result = fst (head gr)
    loopForAcc current
      | next == current = current
      | otherwise = loopForAcc next
      where
        next = set ([nonTerm | (left, right) <- gr, left `elem` current, nonTerm <- right, isValidNonTerm nonTerm] ++ current)

-- Задача 3.c -----------------------------------------
reduce :: Grammar -> Grammar
reduce gr = [(nonTerm, rightProduction) | (nonTerm, rightProduction) <- gr, nonTerm `elem` validNonTerms, all (\char -> char `elem` allTerms || char `elem` validNonTerms) rightProduction]
  where
    allTerms = allTerm gr
    validNonTerms = allValidNonTerms gr

allValidNonTerms :: Grammar -> String
allValidNonTerms gr = [nonTerm | nonTerm <- allNonTerms, nonTerm `elem` allGen && nonTerm `elem` allAcc]
  where
    allGen = buildGen gr
    allAcc = buildAcc gr
    allNonTerms = allNotT gr

-- Задача 4.a -----------------------------------------
findLeftR :: Grammar -> String
findLeftR gr = [nonTerm | nonTerm <- allNonTerms, not (null (leftRecursionRules gr nonTerm)) && not (null (nonLeftRecursionRules gr nonTerm))]
  where
    allNonTerms = allNotT gr

leftRecursionRules :: Grammar -> Char -> [String]
leftRecursionRules gr nonTerm = [rightProduction | (left, rightProduction) <- gr, left == nonTerm, not (null rightProduction), head rightProduction == nonTerm]

nonLeftRecursionRules :: Grammar -> Char -> [String]
nonLeftRecursionRules gr nonTerm = [rightProduction | (left, rightProduction) <- gr, left == nonTerm, null rightProduction || head rightProduction /= nonTerm]

-- Задача 4.b -----------------------------------------
deleteLeftR :: Grammar -> Char -> Grammar
deleteLeftR gr n
  | null leftRecursionRulesList = gr
  | otherwise = concatMap process gr ++ newRules
  where
    leftRecursionRulesList = leftRecursionRules gr n
    nonLeftRecursionRulesList = nonLeftRecursionRules gr n
    newMinNonTerm = newMinN gr
    newRules = [(newMinNonTerm, tail rightProduction ++ [newMinNonTerm]) | rightProduction <- leftRecursionRulesList] ++ [(newMinNonTerm, "")]

    process (nonTerm, rightProduction)
      | nonTerm == n && rightProduction `elem` nonLeftRecursionRulesList = [(nonTerm, rightProduction ++ [newMinNonTerm])]
      | nonTerm == n && rightProduction `elem` leftRecursionRulesList = []
      | otherwise = [(nonTerm, rightProduction)]

-- Задача 5.a -----------------------------------------
isFact :: Grammar -> Char -> Bool
isFact gr n = 
  let rules = [rightProduction | (left, rightProduction) <- gr, left == n]
  in length rules >= 2 && any (\rule -> any (isPrefix rule) (filter (/= rule) rules)) rules

-- Задача 5.b -----------------------------------------
deleteFact :: Char -> String -> Grammar -> Grammar
deleteFact n p gr
  | null samePrefixRules = gr
  | otherwise = newMainRules : allNewRules ++ concatMap process gr
  where
    samePrefixRules = [rightProduction | (left, rightProduction) <- gr, left == n, p `isPrefix` rightProduction]
    newMinNonTerm = newMinN gr
    nonRelatedRules = [rightProduction | (left, rightProduction) <- gr, left == n, not (p `isPrefix` rightProduction)]
    newNonTermRules = [(newMinNonTerm, drop (length p) rightProduction) | rightProduction <- samePrefixRules]
    newMainRules = (n, p ++ [newMinNonTerm])
    allNewRules = if ("" `elem` map snd newNonTermRules)
              then newNonTermRules
              else newNonTermRules ++ [(newMinNonTerm, "")]

    process (left, rightProduction)
      | left == n && rightProduction `elem` samePrefixRules = []
      | left == n && rightProduction `elem` nonRelatedRules = [(left, rightProduction)]
      | otherwise = [(left, rightProduction)]

isPrefix :: String -> String -> Bool
isPrefix bs xs
  | null bs = True
  | null xs = False
  | otherwise = head bs == head xs && isPrefix (tail bs) (tail xs)

-- Задача 6.a -----------------------------------------
isLeftDerivationS :: Grammar -> DerivationS -> Bool
isLeftDerivationS gr sx
  | null sx = False
  | length sx == 1 = isTerminalWord (head sx)
  | otherwise = loopForLeftDerivationS (head sx) (tail sx) && isTerminalWord (last sx)
  where
    loopForLeftDerivationS currentWord restWords
      | null restWords = True
      | otherwise = case firstNonTerm currentWord of
          Nothing -> False
          Just nonTerm ->
            any
              ( \rightProduction ->
                  replaceFirstChar nonTerm rightProduction currentWord == head restWords
                    && loopForLeftDerivationS (head restWords) (tail restWords)
              )
              rules
            where
              rules = [rightProduction | (left, rightProduction) <- gr, left == nonTerm]

    isTerminalWord w = all isTerm w

replaceFirstChar :: Char -> String -> String -> String
replaceFirstChar nonTerm rightProduction w = case w of
  [] -> []
  (char : chars) -> if char == nonTerm then rightProduction ++ chars else char : replaceFirstChar nonTerm rightProduction chars

firstNonTerm :: String -> Maybe Char
firstNonTerm w = case w of
  [] -> Nothing
  (char : chars) -> if isValidNonTerm char then Just char else firstNonTerm chars

-- Задача 6.b -----------------------------------------
isLeftDerivationR :: Grammar -> DerivationR -> Bool
isLeftDerivationR gr ix
  | null ix || null gr = False
  | otherwise = loopForLeftDerivationR startWord ix
  where
    startWord = [fst (head gr)]

    loopForLeftDerivationR currentWord [] = all isTerm currentWord
    loopForLeftDerivationR currentWord indices
      | idx < 0 || idx >= length gr = False
      | otherwise = case firstNonTerm currentWord of
          Nothing -> False
          Just nonTerm -> left == nonTerm && loopForLeftDerivationR (replaceFirstChar nonTerm rightProduction currentWord) restIndices
      where
        (idx : restIndices) = indices
        left = fst (gr !! idx)
        rightProduction = snd (gr !! idx)

-- Задача 7 -----------------------------------------
fromLeftR :: Grammar -> DerivationR -> DerivationS
fromLeftR gr ix
  | null ix = [startWord]
  | not (isLeftDerivationR gr ix) = []
  | otherwise = startWord : loopForFromLeftR startWord ix
  where
    startWord = [fst (head gr)]

    loopForFromLeftR _ [] = []
    loopForFromLeftR currentWord indices
      | idx < 0 || idx >= length gr = []
      | otherwise = case firstNonTerm currentWord of
          Nothing -> []
          Just nonTerm -> nextWord : loopForFromLeftR nextWord restIndices
            where
              rightProduction = snd (gr !! idx)
              nextWord = replaceFirstChar nonTerm rightProduction currentWord
      where
        (idx : restIndices) = indices

--------------------------------------------------------
--  тестові дані
gr0, gr1, gr1e, gr2 :: Grammar
gr0 = [('S', "aAS"), ('S', "a"), ('A', "SbA"), ('A', "ba")]
gr1 =
  [ ('S', "aSa"),
    ('S', "bSd"),
    ('S', "c"),
    ('S', "aSb"),
    ('D', "aC"),
    ('A', "cBd"),
    ('A', "aAd"),
    ('B', "dAf"),
    ('C', "cS"),
    ('C', "a")
  ]
gr1e = [('S', "aAS"), ('S', "a"), ('a', "SbA"), ('A', "ba"), ('S', "")]
gr2 = [('E', "E+T"), ('E', "T"), ('T', "T*F"), ('T', "F"), ('F', "d"), ('F', "(E)")]

gr0S, gr0Se :: [String]
gr0S = ["S", "aAS", "aSbAS", "aabAS", "aabbaS", "aabbaa"]
gr0Se = ["S", "aAS", "aSbAS", "aabAS", "aabbaS", "aabba"]

gr0R :: DerivationR
gr0R = [0, 2, 1, 3, 1]
