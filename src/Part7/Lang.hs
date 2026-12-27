module Part7.Lang (Lang (..), Statement (..), parse) where

import Control.Applicative (many, (<|>))
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import Data.List (isPrefixOf)
import Part7.Parser (Parser (..), anyCharP, charP, eofP, optional, stringP)

data Lang = Graph (Maybe String) [Statement]
  deriving (Show, Eq)

data Statement
  = Node String [(String, String)]
  | Edge String String [(String, String)]
  deriving (Show, Eq)

parse :: String -> Either String Lang
parse input
  | '\0' `elem` input = Left "NUL is not allowed in DOT input"
  | otherwise = snd <$> runParser (graphP <* eofP) input

graphP :: Parser Lang
graphP = do
  spacesP
  keyword <- wordP
  if map toLower keyword == "digraph"
    then pure ()
    else fail "Expected 'digraph'"
  input <- remainingInput
  name <- case input of
    c : _ | c == '"' || isNameStart c -> Just <$> identifierP
    _ -> pure Nothing
  symbol "{"
  statements <- statementsP
  symbol "}"
  pure (Graph name statements)

statementsP :: Parser [Statement]
statementsP = do
  input <- remainingInput
  case input of
    '}' : _ -> pure []
    [] -> fail "Expected '}'"
    _ -> do
      statement <- statementP <* optional () (symbol ";")
      (statement :) <$> statementsP

statementP :: Parser Statement
statementP = do
  source <- identifierP
  hasArrow <- nextIs "->"
  makeStatement <-
    if hasArrow
      then Edge source <$> (symbol "->" *> identifierAs "an edge target after '->'")
      else pure (Node source)
  hasAttributes <- nextIs "["
  attributes <- if hasAttributes then attributesP else pure []
  pure (makeStatement attributes)

attributesP :: Parser [(String, String)]
attributesP = do
  symbol "["
  emptyList <- nextIs "]"
  attributes <- if emptyList then pure [] else attributeListP
  symbol "]"
  pure attributes
  where
    attributeListP = do
      attribute <- attributeP
      hasComma <- nextIs ","
      rest <- if hasComma then symbol "," *> attributeListP else pure []
      pure (attribute : rest)

attributeP :: Parser (String, String)
attributeP = do
  key <- identifierAs "an attribute name"
  symbol "="
  value <- identifierAs "an attribute value"
  pure (key, value)

identifierP :: Parser String
identifierP = identifierAs "an identifier"

identifierAs :: String -> Parser String
identifierAs expected = do
  input <- remainingInput
  case input of
    '"' : _ -> quotedIdentifierP
    c : _ | isNameStart c -> bareIdentifierP expected
    _ -> fail ("Expected " ++ expected)

bareIdentifierP :: String -> Parser String
bareIdentifierP expected = do
  name <- wordP
  if map toLower name `elem` ["strict", "graph", "digraph", "node", "edge", "subgraph"]
    then fail ("Expected " ++ expected ++ ", found keyword " ++ show name)
    else pure name

quotedIdentifierP :: Parser String
quotedIdentifierP = lexeme $ do
  charP '"'
  parts <- many quotedPart
  charP '"' <|> fail "Unterminated quoted string"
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
    isNameChar c = isNameStart c || isDigit c

isNameStart :: Char -> Bool
isNameStart c = isAsciiLower c || isAsciiUpper c || c == '_'

nextIs :: String -> Parser Bool
nextIs prefix = isPrefixOf prefix <$> remainingInput

remainingInput :: Parser String
remainingInput = Parser $ \input -> Right (input, input)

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
