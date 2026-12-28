{-# LANGUAGE InstanceSigs #-}

module Part7.Parser where

import Control.Applicative (Alternative (..))

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
  fmap f p = Parser $ \input ->
    case runParser p input of
      Left err -> Left err
      Right (rest, x) -> Right (rest, f x)

instance Applicative Parser where
  pure x = Parser $ (\input -> Right $ (input, x))
  (<*>) :: Parser (a -> b) -> Parser a -> Parser b
  pf <*> px = Parser $ \input ->
    case runParser pf input of
      Left err -> Left err
      Right (rest, f) ->
        case runParser px rest of
          Left err -> Left err
          Right (rest', x) -> Right (rest', f x)

instance Alternative Parser where
  (<|>) :: Parser a -> Parser a -> Parser a
  p1 <|> p2 = Parser $ \input ->
    case runParser p1 input of
      Right result -> Right result
      Left err1 ->
        case runParser p2 input of
          Right result -> Right result
          Left err2 -> Left (err1 ++ "; " ++ err2)

  empty :: Parser a
  empty = fail "parse error"

instance Monad Parser where
  (>>=) :: Parser a -> (a -> Parser b) -> Parser b
  p >>= f = Parser $ \input ->
    case runParser p input of
      Left err -> Left err
      Right (rest, x) -> runParser (f x) rest

instance MonadFail Parser where
  fail msg = Parser $ \_ -> Left msg

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser $ \input ->
  case input of
    [] -> Right ([], ())
    _ -> Left "expected EOF"

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c = Parser $ \input ->
  case input of
    [] -> Left "expected char, got EOF"
    (h : l) -> if h == c then Right (l, ()) else Left $ "expected '" ++ [c] ++ "', got '" ++ [h] ++ "'"

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser $ \input ->
  case input of
    [] -> Left "expected char, got EOF"
    (h : l) -> Right (l, h)

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP [] = pure ()
stringP (h : t) = charP h >> stringP t

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = sepBy1 p sepP <|> pure []

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = do
  x <- p
  xs <- many (sepP >> p)
  pure (x : xs)

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def p = p <|> pure def
