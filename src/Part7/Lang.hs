module Part7.Lang (Lang (..), Statement (..), parse) where

import Control.Applicative (many)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import Part7.Parser (Parser, anyCharP, eofP, optional, runParser, stringP)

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
  if hasArrow
    then do
      target <- identifierP
      pure (Edge source target [])
    else pure (Node source [])

identifierP :: Parser String
identifierP = do
  name <- wordP
  if map toLower name `elem` ["strict", "graph", "digraph", "node", "edge", "subgraph"]
    then fail "Expected an identifier"
    else pure name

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
