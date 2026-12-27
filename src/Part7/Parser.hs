module Part7.Parser where

import Control.Applicative (Alternative (..))

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
  fmap transform parser = Parser $ \input ->
    case runParser parser input of
      Left message -> Left message
      Right (rest, value) -> Right (rest, transform value)

instance Applicative Parser where
  pure value = Parser $ \input -> Right (input, value)

  functionParser <*> valueParser = Parser $ \input ->
    case runParser functionParser input of
      Left message -> Left message
      Right (afterFunction, transform) ->
        case runParser valueParser afterFunction of
          Left message -> Left message
          Right (rest, value) -> Right (rest, transform value)

instance Alternative Parser where
  empty = fail ""

  first <|> second = Parser $ \input ->
    case runParser first input of
      Right result -> Right result
      Left firstError ->
        case runParser second input of
          Left "" -> Left firstError
          result -> result

instance Monad Parser where
  parser >>= next = Parser $ \input ->
    case runParser parser input of
      Left message -> Left message
      Right (rest, value) -> runParser (next value) rest

instance MonadFail Parser where
  fail message = Parser $ \_ -> Left message

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser $ \input ->
  case input of
    [] -> Right ("", ())
    _ -> Left "Expected end of input"

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP expected = Parser $ \input ->
  case input of
    actual : rest | actual == expected -> Right (rest, ())
    _ -> Left ("Expected " ++ show expected)

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser $ \input ->
  case input of
    c : rest -> Right (rest, c)
    [] -> Left "Expected a character"

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP = mapM_ charP

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy element separator = optional [] (sepBy1 element separator)

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 element separator = do
  first <- element
  rest <- many (separator *> element)
  pure (first : rest)

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional fallback parser = parser <|> pure fallback
