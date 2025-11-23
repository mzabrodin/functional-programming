{-# OPTIONS_GHC -Wall #-}

module Lab07 where

import Text.ParserCombinators.Parsec

-- 1 -----------------------------------------
fullBrace :: Parser ()
fullBrace = do
  spaces
  fullb
  eof
  return ()

fullb :: Parser ()
fullb = option () ball

brackets :: Char -> Char -> Parser ()
brackets open close = do
  _ <- between (char open) (char close) (spaces >> fullb)
  spaces
  fullb
  return ()

ball :: Parser ()
ball = brackets '(' ')' <|> brackets '[' ']' <|> brackets '{' '}' <|> spaces

balance :: String -> Bool
balance str = either (const False) (const True) (parse fullBrace "" str)

-- 2 -----------------------------------------
fullRight :: Parser Integer
fullRight = do
  val <- exprR
  eof
  return val

decimalR :: Parser Integer
decimalR = read <$> many1 digit

opR :: Char -> (Integer -> Integer -> Integer) -> Parser (Integer -> Integer -> Integer)
opR operation func =
  do
    _ <- char operation
    return func

infixop :: Parser (Integer -> Integer -> Integer)
infixop = opR '+' (+) <|> opR '-' (-) <|> opR '*' (*)

termR :: Parser Integer
termR = between (char '(') (char ')') exprR <|> decimalR

exprR :: Parser Integer
exprR = chainr1 termR infixop

anRight :: String -> Maybe Integer
anRight str = case (parse fullRight "" str) of
  Left _ -> Nothing
  Right v -> Just v

-- 3 -----------------------------------------
fullLeft :: Parser Integer
fullLeft = do
  spaces
  val <- exprL
  eof
  return val

lexem :: Parser a -> Parser a
lexem parser = do
  a <- parser
  spaces
  return a

symbol :: Char -> Parser Char
symbol s = lexem (char s)

decimalL :: Parser Integer
decimalL = lexem (read <$> many1 digit)

opL :: Char -> (Integer -> Integer -> Integer) -> Parser (Integer -> Integer -> Integer)
opL operation func = do
  _ <- symbol operation
  return func

infixopL :: Parser (Integer -> Integer -> Integer)
infixopL = opL '+' (+) <|> opL '-' (-) <|> opL '*' (*)

termL :: Parser Integer
termL = between (symbol '(') (symbol ')') exprL <|> decimalL

exprL :: Parser Integer
exprL = chainl1 termL infixopL

anLeft :: String -> Maybe Integer
anLeft str = case (parse fullLeft "" str) of
  Left _ -> Nothing
  Right v -> Just v

-- 4 -----------------------------------------
data Bexp
  = Bvalue Bool
  | Bvar Char
  | Not Bexp
  | And Bexp Bexp
  | Or Bexp Bexp
  deriving (Eq, Show)

fullBe :: Parser Bexp
fullBe = do
  val <- bexpr
  eof
  return val

bvar :: Parser Bexp
bvar = Bvar <$> letter

boolParser :: String -> Parser Bexp
boolParser s = string s >> return (Bvalue (s == "true"))

bdis :: Parser Bexp
bdis =
  between (char '(') (char ')') bexpr
    <|> (char '!' >> Not <$> bdis)
    <|> boolParser "true"
    <|> boolParser "false"
    <|> bvar

bcon :: Parser Bexp
bcon = chainl1 bdis (char '&' >> return And)

bexpr :: Parser Bexp
bexpr = chainl1 bcon (char '|' >> return Or)

anBexp :: String -> Maybe Bexp
anBexp str = case (parse fullBe "" str) of
  Left _ -> Nothing
  Right ex -> Just ex

-- 5 -----------------------------------------
type Name = String

type Attributes = [(String, String)]

data XML = Text String | Element Name Attributes [XML] deriving (Eq, Show)

fullXML :: Parser XML
fullXML = do
  spaces
  val <- element
  spaces
  eof
  return val

text :: Parser XML
text = do
  str <- many1 (satisfy (\c -> c /= '<' && c /= '>'))
  return (Text str)

value :: Parser String
value = many (satisfy (/= '\"'))

fullValue :: Parser String
fullValue = between (char '\"') (char '\"') value

name :: Parser Name
name = (:) <$> letter <*> many (letter <|> digit <|> char '.' <|> char '-')

element :: Parser XML
element = do
  _ <- char '<'
  n1 <- name
  attrs <- many attrib
  _ <- char '>'
  xmls <- many (try xml)
  _ <- char '<'
  _ <- char '/'
  n2 <- name
  _ <- char '>'
  if n1 /= n2
    then fail "no closing tag found"
    else return (Element n1 attrs xmls)

attrib :: Parser (String, String)
attrib = do
  _ <- spaces
  n <- name
  _ <- spaces
  _ <- char '='
  _ <- spaces
  fv <- fullValue
  return (n, fv)

xml :: Parser XML
xml = element <|> text

anXML :: String -> Maybe XML
anXML str = case (parse fullXML "" str) of
  Left _ -> Nothing
  Right res -> Just res

---------------------------------------------
--- testing data
---------------------------------------------
casablanca :: String
casablanca =
  "<film title=\"Casablanca\">\n  <director>Michael Curtiz</director>\n  <year>1942\
  \</year>\n</film>\n\n\n"

casablancaParsed :: XML
casablancaParsed =
  Element
    "film"
    [("title", "Casablanca")]
    [ Text "\n  ",
      Element "director" [] [Text "Michael Curtiz"],
      Text "\n  ",
      Element "year" [] [Text "1942"],
      Text "\n"
    ]
