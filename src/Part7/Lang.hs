module Part7.Lang (Lang (..), Statement (..), parse) where

import Control.Applicative (many, (<|>))
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import Part7.Parser (Parser, anyCharP, charP, eofP, optional, runParser, sepBy, stringP)

data Lang = Graph (Maybe String) [Statement]
  deriving (Show, Eq)

data Statement
  = Node String [(String, String)]
  | Edge String String [(String, String)]
  deriving (Show, Eq)

parse :: String -> Either String Lang
parse input = snd <$> runParser (graphP <* eofP) input

graphP :: Parser Lang
graphP = do
  spacesP
  keyword <- wordP
  if map toLower keyword == "digraph"
    then pure ()
    else fail "Expected 'digraph'"
  name <- optional Nothing (Just <$> identifierP)
  symbol "{"
  statements <- many (statementP <* optional () (symbol ";"))
  symbol "}"
  pure (Graph name statements)

statementP :: Parser Statement
statementP = do
  source <- identifierP
  hasArrow <- optional False (True <$ symbol "->")
  makeStatement <-
    if hasArrow
      then Edge source <$> identifierP
      else pure (Node source)
  attributes <- optional [] attributesP
  pure (makeStatement attributes)

attributesP :: Parser [(String, String)]
attributesP = symbol "[" *> sepBy attributeP (symbol ",") <* symbol "]"

attributeP :: Parser (String, String)
attributeP = do
  key <- identifierP
  symbol "="
  value <- identifierP
  pure (key, value)

identifierP :: Parser String
identifierP = quotedIdentifierP <|> bareIdentifierP

bareIdentifierP :: Parser String
bareIdentifierP = do
  name <- wordP
  if map toLower name `elem` ["strict", "graph", "digraph", "node", "edge", "subgraph"]
    then fail "Expected an identifier"
    else pure name

quotedIdentifierP :: Parser String
quotedIdentifierP = lexeme $ do
  charP '"'
  parts <- many quotedPart
  charP '"'
  pure (concat parts)
  where
    quotedPart =
      "\"" <$ stringP "\\\""
        <|> "\\\\" <$ stringP "\\\\"
        <|> "" <$ stringP "\\\n"
        <|> (: []) <$> satisfyP "a quoted character" (/= '"')

wordP :: Parser String
wordP = lexeme $ do
  first <- satisfyP "a letter or underscore" isNameStart
  rest <- many (satisfyP "a letter, digit or underscore" isNameChar)
  pure (first : rest)
  where
    isNameStart c = isAsciiLower c || isAsciiUpper c || c == '_'
    isNameChar c = isNameStart c || isDigit c

symbol :: String -> Parser ()
symbol text = lexeme (stringP text)

lexeme :: Parser a -> Parser a
lexeme parser = parser <* spacesP

spacesP :: Parser ()
spacesP = () <$ many (satisfyP "whitespace" (`elem` " \t\n\r"))

satisfyP :: String -> (Char -> Bool) -> Parser Char
satisfyP expected accepts = do
  c <- anyCharP
  if accepts c
    then pure c
    else fail ("Expected " ++ expected)
