{-# OPTIONS_GHC -Wall #-}

module Lab10 where

import Data.Char (isDigit)
import Data.List
import Text.ParserCombinators.Parsec

data Value = I Int | B Bool deriving (Show, Eq)

data Exp
  = Var String -- Змінна
  | Const Value -- константа
  | Op Exp Bop Exp -- Операція
  deriving (Show, Eq)

-- Бінарні (2-аргумента) оператори
data Bop
  = Plus
  | Minus
  | Times
  | Div
  | Gt
  | Ge
  | Lt
  | Le
  | Eql
  | And
  | Or
  deriving (Show, Eq)

data Stmt
  = Assign String Exp
  | Read String
  | Write Exp
  | Incr String
  | If Exp Stmt
  | While Exp Stmt
  | For Stmt Exp Stmt Stmt
  | Block [(String, Type)] [Stmt]
  deriving (Show, Eq)

data Type = It | Bt deriving (Show, Eq)

type Program = Stmt

type StateW = ([String], [(String, Value)], [String])

type VarEnv = [(String, Type)]

-- Задача 1 -----------------------------------------
getValue :: StateW -> String -> Value
getValue st id = case lookup id memory of
  Just value -> value
  Nothing -> error "state does not contain the variable"
  where
    (_, memory, _) = st

updValue :: StateW -> String -> Value -> StateW
updValue st id v = (input, updateRec memory (id, v), output)
  where
    (input, memory, output) = st

updateRec :: [(String, Value)] -> (String, Value) -> [(String, Value)]
updateRec memory new = case memory of
  [] -> []
  ((memoryIdentifier, memoryValue) : restMemory) ->
    if memoryIdentifier == fst new
      then (memoryIdentifier, snd new) : restMemory
      else (memoryIdentifier, memoryValue) : updateRec restMemory new

-- Задача 2 -----------------------------------------
readValue :: StateW -> Type -> (StateW, Value)
readValue st t = case input of
  [] -> defaultVal
  (toRead : restInput) -> case t of
    Bt -> case toRead of
      "True" -> (newState, B True)
      "False" -> (newState, B False)
      _ -> defaultVal
    It ->
      if not (null toRead) && (head toRead == '-' || isDigit (head toRead))
        then case reads toRead of
          [(value, "")] -> (newState, I value)
          _ -> defaultVal
        else defaultVal
    where
      newState = (restInput, memory, output)
  where
    (input, memory, output) = st
    defaultVal =
      ( st,
        defaultValue t
      )

defaultValue :: Type -> Value
defaultValue t = case t of
  Bt -> B False
  It -> I 0

-- Задача 3 -----------------------------------------
writeValue :: StateW -> Value -> StateW
writeValue st v = (input, memory, output ++ [newValue])
  where
    (input, memory, output) = st
    newValue = case v of
      I n -> show n
      B b -> show b

-- Задача 4 -----------------------------------------
evExp :: StateW -> Exp -> Value
evExp st e = case e of
  Var identifier -> getValue st identifier
  Const value -> value
  Op left operator right -> bop operator (evExp st left) (evExp st right)

bop :: Bop -> Value -> Value -> Value
bop operator left right = case (left, right) of
  (B l, B r) -> case operator of
    And -> B (l && r)
    Or -> B (l || r)
    _ -> error "invalid operation for boolean values"
  (I l, I r) -> case operator of
    Plus -> I (l + r)
    Minus -> I (l - r)
    Times -> I (l * r)
    Div -> if r /= 0 then I (l `div` r) else error "division by zero"
    Gt -> B (l > r)
    Ge -> B (l >= r)
    Lt -> B (l < r)
    Le -> B (l <= r)
    Eql -> B (l == r)
    _ -> error "invalid operation for integer values"
  _ -> error "type mismatch between operators"

-- Задача 5 -----------------------------------------
evStmt :: StateW -> Stmt -> StateW
evStmt st stmt = case stmt of
  Assign identifier expression -> updValue st identifier (evExp st expression)
  Read identifier -> updValue newState identifier newValue
    where
      currentValue = getValue st identifier
      valueType = case currentValue of
        I _ -> It
        B _ -> Bt
      (newState, newValue) = readValue st valueType
  Write expression -> writeValue st (evExp st expression)
  Incr identifier -> case getValue st identifier of
    I value -> updValue st identifier (I (value + 1))
    _ -> error "wrong type for increment"
  If expression bodyStmt -> case evExp st expression of
    B True -> evStmt st bodyStmt
    B False -> st
    _ -> error "condition expression is not boolean"
  While expression bodyStmt -> whileLoop st
    where
      whileLoop state = case evExp state expression of
        B True -> whileLoop (evStmt state bodyStmt)
        B False -> state
        _ -> error "condition expression is not boolean"
  For initStmt expression updateStmt bodyStmt -> forLoop (evStmt st initStmt)
    where
      forLoop state = case evExp state expression of
        B True -> forLoop (evStmt (evStmt state bodyStmt) updateStmt)
        B False -> state
        _ -> error "condition expression is not boolean"
  Block blockMemory bodyStmt -> (inputAfter, memoryAfter, outputAfter)
    where
      (input, memory, output) = st
      newMemory = [(identifier, defaultValue valueType) | (identifier, valueType) <- blockMemory] ++ memory
      newState = (input, newMemory, output)
      (inputAfter, memoryMerged, outputAfter) = foldl evStmt newState bodyStmt
      memoryAfter = drop (length blockMemory) memoryMerged

evProgram :: Program -> [String] -> [String]
evProgram st ix = output
  where
    (_, _, output) = evStmt (ix, [], []) st

---- Перевірка контекстних умов -----------------------
-- Задача 6 -----------------------------------------
iswfOp :: Bop -> [Type] -> Maybe Type
iswfOp bop ts = case ts of
  [Bt, Bt] -> case bop of
    And -> Just Bt
    Or -> Just Bt
    _ -> Nothing
  [It, It] -> case bop of
    Plus -> Just It
    Minus -> Just It
    Times -> Just It
    Div -> Just It
    Gt -> Just Bt
    Ge -> Just Bt
    Lt -> Just Bt
    Le -> Just Bt
    Eql -> Just Bt
    _ -> Nothing
  _ -> Nothing

iswfExp :: Exp -> VarEnv -> Maybe Type
iswfExp e ve = case e of
  Var identifier -> lookup identifier ve
  Const value -> case value of
    I _ -> Just It
    B _ -> Just Bt
  Op left operator right -> case (iswfExp left ve, iswfExp right ve) of
    (Just l, Just r) -> iswfOp operator [l, r]
    _ -> Nothing

-- Задача 7 -----------------------------------------
iswfStmt :: Stmt -> VarEnv -> Bool
iswfStmt stmt ve = case stmt of
  Assign identifier expression -> case (lookup identifier ve, iswfExp expression ve) of
    (Just variableType, Just expressionType) -> variableType == expressionType
    _ -> False
  Read identifier -> case lookup identifier ve of
    Just _ -> True
    Nothing -> False
  Write expression -> case iswfExp expression ve of
    Just _ -> True
    Nothing -> False
  Incr identifier -> Just It == lookup identifier ve
  If expression bodyStmt -> Just Bt == iswfExp expression ve && iswfStmt bodyStmt ve
  While expression bodyStmt -> Just Bt == iswfExp expression ve && iswfStmt bodyStmt ve
  For initStmt expression updateStmt bodyStmt ->
    iswfStmt initStmt ve
      && Just Bt == iswfExp expression ve
      && iswfStmt updateStmt ve
      && iswfStmt bodyStmt ve
  Block blockMemory bodyStmt -> allUnique && all (`iswfStmt` newVerEnv) bodyStmt
    where
      names = map fst blockMemory
      allUnique = length names == length (nub names)
      newVerEnv = blockMemory ++ ve

iswfProgram :: Program -> Bool
iswfProgram st = iswfStmt st []

---- Синтаксичний аналіз -------
-- Задача 8 -----------------------------------------
lexem :: Parser a -> Parser a
lexem p = do a <- p; spaces; return a

keyword :: String -> Parser ()
keyword st = try (lexem (string st >> notFollowedBy alphaNum))

number :: Parser Int
number = lexem (do value <- many1 digit; return (read value))

identif :: Parser String
identif =
  lexem
    ( do
        firstChar <- letter
        restChars <- many alphaNum
        return (firstChar : restChars)
    )

iden :: Parser String
iden =
  try
    ( do
        nm <- identif
        if (any (nm ==) ["int", "bool", "read", "write", "if", "while", "for", "true", "false"])
          then unexpected ("reserved word " ++ show nm)
          else return nm
    )

oper :: String -> Bop -> Parser Bop
oper str bop = lexem (string str >> return bop)

addOp :: Parser Bop
addOp = oper "+" Plus <|> oper "-" Minus

mulOp :: Parser Bop
mulOp = oper "*" Times <|> oper "/" Div

relOp :: Parser Bop
relOp =
  try (oper "<=" Le)
    <|> oper "<" Lt
    <|> try (oper ">=" Ge)
    <|> oper ">" Gt
    <|> oper "==" Eql

disOp :: Parser Bop
disOp = oper "&" And

conOp :: Parser Bop
conOp = oper "|" Or

symbol :: Char -> Parser ()
symbol c = lexem (char c >> return ())

typeP :: Parser Type
typeP = (keyword "int" >> return It) <|> (keyword "bool" >> return Bt)

expOp :: Parser Bop -> Parser (Exp -> Exp -> Exp)
expOp p = do x <- lexem p; return (flip Op x)

expr :: Parser Exp
expr = chainl1 disj (expOp disOp)

disj :: Parser Exp
disj = chainl1 conj (expOp conOp)

conj :: Parser Exp
conj = do
  left <- relat
  ( do
      op <- relOp
      right <- relat
      return (Op left op right)
    )
    <|> return left

relat :: Parser Exp
relat = chainl1 term (expOp addOp)

term :: Parser Exp
term = chainl1 factor (expOp mulOp)

factor :: Parser Exp
factor =
  do symbol '('; x <- expr; symbol ')'; return x
    <|> do nm <- lexem number; return (Const (I nm))
    <|> do keyword "true"; return (Const (B True))
    <|> do keyword "false"; return (Const (B False))
    <|> do cs <- lexem iden; return (Var cs)
    <?> "factor"

stmt :: Parser Stmt
stmt =
  do keyword "for"; forSt
    <|> do keyword "while"; whileSt
    <|> do keyword "if"; ifSt
    <|> do keyword "read"; inSt
    <|> do keyword "write"; outSt
    <|> do var <- lexem iden; assignSt var
    <|> blockSt
    <?> "statement"

forSt :: Parser Stmt
forSt = do
  symbol '('
  initStmt <- stmt
  symbol ';'
  expression <- expr
  symbol ';'
  updateStmt <- stmt
  symbol ')'
  bodyStmt <- stmt
  return (For initStmt expression updateStmt bodyStmt)

whileSt :: Parser Stmt
whileSt = do
  symbol '('
  expression <- expr
  symbol ')'
  bodyStmt <- stmt
  return (While expression bodyStmt)

ifSt :: Parser Stmt
ifSt = do
  symbol '('
  expression <- expr
  symbol ')'
  bodyStmt <- stmt
  return (If expression bodyStmt)

inSt :: Parser Stmt
inSt = do identifier <- lexem iden; return (Read identifier)

outSt :: Parser Stmt
outSt = do
  expression <- expr
  return (Write expression)

assignSt :: String -> Parser Stmt
assignSt identifier =
  try
    ( do
        _ <- lexem (string ":=")
        expression <- expr
        return (Assign identifier expression)
    )
    <|> ( do
            _ <- lexem (string "++")
            return (Incr identifier)
        )

listID :: Parser [String]
listID = do sepBy1 iden (symbol ',')

listSt :: Parser [Stmt]
listSt = do sepBy1 stmt (symbol ';')

blockSt :: Parser Stmt
blockSt = do
  symbol '{'
  typesAndIDs <- many (do t <- typeP; ids <- listID; symbol ';'; return [(idn, t) | idn <- ids])
  body <- listSt
  symbol '}'
  return (Block (concat typesAndIDs) body)

program :: Parser Stmt
program = do spaces; r <- stmt; eof; return r

parseLng :: String -> Maybe Program
parseLng s = case parse program "" s of
  Left _ -> Nothing
  Right prog -> Just prog

-- Програми -------------------------------------------
squareRoot :: Program
squareRoot =
  Block
    [("a", It), ("b", It)]
    [ Read "a",
      Assign "b" (Const (I 0)),
      If
        (Op (Var "a") Ge (Const (I 0)))
        ( Block
            [("c", Bt)]
            [ Assign "c" (Const (B True)),
              While
                (Var "c")
                ( Block
                    []
                    [ (Incr "b"),
                      Assign "c" (Op (Var "a") Ge (Op (Var "b") Times (Var "b")))
                    ]
                )
            ]
        ),
      Write (Op (Var "b") Minus (Const (I 1)))
    ]

squareRootS :: String
squareRootS =
  "{int a, b; \
  \ read a; b := 0; \
  \ if (a>= 0)\
  \    {bool c; c:=true; while(c) {b++; c:= a >= b*b}\
  \    };\
  \  write (b-1)\
  \ }"

fibonacci :: Program
fibonacci =
  Block
    [("in", It), ("out", It)]
    [ Read "in",
      Assign "out" (Const (I 0)),
      If
        (Op (Var "in") Ge (Const (I 0)))
        ( Block
            [("f0", It), ("f1", It), ("c", It)]
            [ Assign "f0" (Const (I 1)),
              Assign "f1" (Const (I 1)),
              Assign "out" (Const (I 1)),
              If
                (Op (Var "in") Gt (Const (I 1)))
                ( For
                    (Assign "c" (Const (I 1)))
                    (Op (Var "c") Lt (Var "in"))
                    (Incr "c")
                    ( Block
                        []
                        [ Assign "out" (Op (Var "f0") Plus (Var "f1")),
                          Assign "f0" (Var "f1"),
                          Assign "f1" (Var "out")
                        ]
                    )
                )
            ]
        ),
      Write (Var "out")
    ]

fibonacciS :: String
fibonacciS =
  " {int in, out; read in; out := 0; \n\
  \if (in>=0){int f0, f1,c; \n\
  \           f0 := 1; f1 := 1; out := 1; \n\
  \           if(in>1) \n \
  \              for (c := 1; c < in; c++) {\n\
  \                   out := f0 + f1; f0 := f1; f1 := out\n\
  \              }\n\
  \          }; \n\
  \write out \n\
  \}"
