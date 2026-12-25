module Part7.Parser where
import           Control.Applicative (Alternative (..))
import           Control.Monad       (replicateM, when)
import           Data.Bifunctor      (first, second)

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
  fmap f (Parser parse) = Parser $ fmap (second f) . parse

instance Applicative Parser where
  pure a = Parser (\s -> Right (s, a))

  Parser parseF <*> Parser parseA = Parser $ \s -> do
    (s1, f) <- parseF s
    second f <$> parseA s1

instance Alternative Parser where
  Parser parseA <|> Parser parseB = Parser $ \s ->
    case parseA s of
      Left err -> first (combineErrors err) (parseB s)
      success  -> success
    where
      combineErrors "" b = b
      combineErrors a "" = a
      combineErrors a b  = a ++ "\n" ++ b

  empty = fail ""

instance Monad Parser where
  Parser parseA >>= action = Parser $ \s -> do
    (rest, a) <- parseA s
    runParser (action a) rest

instance MonadFail Parser where
  fail = Parser . const . Left

-- | Добавляет контекст к ошибке, не меняя результат успешного разбора.
withContext :: String -> Parser a -> Parser a
withContext context (Parser parse) = Parser $ first ((context ++ ": ") ++) . parse

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser check
  where
    check [] = Right ([], ())
    check (c:_) = Left $ "Expected end of file, got " ++ show c

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c = Parser impl
  where
    impl [] = Left $ "Expected " ++ show c ++ ", got empty string"
    impl (chr:rest)
      | chr == c  = Right (rest, ())
      | otherwise = Left $ "Expected " ++ show c ++ ", got " ++ show chr

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser impl
  where
    impl [] = Left "Expected any char, got empty string"
    impl (c:rest) = Right (rest, c)

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP = mapM_ charP

-- | Читает ноль или больше элементов p с разделителем sepP.
-- Как и в sepBy1, каждая успешная пара sepP и p должна расходовать ввод.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = optional [] (sepBy1 p sepP)

-- | Читает один или больше элементов p с разделителем sepP.
-- Чтобы many завершился, успешный разбор `sepP *> p` должен расходовать ввод.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = (:) <$> p <*> many (sepP *> p)

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def p = p <|> pure def

-- | При успехе p возвращает True и сохраняет его остаток ввода.
-- При ошибке возвращает False и восстанавливает исходный ввод.
succeeds :: Parser a -> Parser Bool
succeeds p = optional False (True <$ p)

-- | Если end успешен, потребляет его и возвращает result.
-- Иначе запускает next на исходном вводе, сохраняя его ошибку.
stopIf :: Parser a -> b -> Parser b -> Parser b
stopIf end result next = do
  done <- succeeds end
  if done then pure result else next

-- | Читает и возвращает первый символ, если он удовлетворяет предикату.
-- На пустом вводе или при несовпадении возвращает ошибку.
satisfy :: (Char -> Bool) -> Parser Char
satisfy predicate = do
  c <- anyCharP
  if predicate c
    then pure c
    else fail $ "Unexpected character " ++ show c

-- | Читает и возвращает один символ из заданного списка.
-- Если ввод пуст или первый символ не входит в список, возвращает ошибку.
oneOf :: [Char] -> Parser Char
oneOf chars = satisfy (`elem` chars)

-- | Читает и возвращает один символ, которого нет в заданном списке.
-- Если ввод пуст или первый символ входит в список, возвращает ошибку.
noneOf :: [Char] -> Parser Char
noneOf chars = satisfy (`notElem` chars)

-- | `between open close p` последовательно разбирает open, p и close.
-- Все три части обязательны. Возвращает только результат p.
between :: Parser a -> Parser b -> Parser c -> Parser c
between open close p = open *> p <* close

-- | `count n p` запускает p ровно n раз и возвращает результаты по порядку.
-- При n <= 0 возвращает пустой список без чтения ввода.
count :: Int -> Parser a -> Parser [a]
count = replicateM

-- | `countBetween lo hi p` для 0 <= lo <= hi читает как можно больше
-- повторений p, но не более hi. Если их меньше lo, возвращает ошибку.
-- Результаты идут по порядку. Неудачная попытка не расходует ввод.
countBetween :: Int -> Int -> Parser a -> Parser [a]
countBetween lo hi p
  | lo < 0    = fail "countBetween: lo must be non-negative"
  | hi < lo   = fail "countBetween: hi must be at least lo"
  | otherwise = liftA2 (++) (count lo p) (atMost (hi - lo) p)

-- | Читает до hi повторений p. При hi <= 0 оставляет ввод нетронутым.
atMost :: Int -> Parser a -> Parser [a]
atMost hi p
  | hi <= 0   = pure []
  | otherwise = optional [] $ liftA2 (:) p (atMost (hi - 1) p)

-- | Возвращает результат p, оставляя исходный ввод нетронутым.
-- Если p завершается ошибкой, возвращает эту ошибку.
lookAhead :: Parser a -> Parser a
lookAhead (Parser parseP) = Parser $ \s -> do
  (_, x) <- parseP s
  pure (s, x)

-- | Успешен только при ошибке p. Не расходует ввод.
-- Если p успешен даже без чтения символов, возвращает ошибку.
notFollowedBy :: Parser a -> Parser ()
notFollowedBy p = do
  matched <- succeeds p
  when matched $ fail "Unexpected match in notFollowedBy"

-- | `manyTill p end` перед каждым запуском p проверяет end.
-- Читает первый найденный end и возвращает только результаты p по порядку.
-- Если ни end, ни p не подходят, возвращает ошибку. При успехе p должен читать ввод.
manyTill :: Parser a -> Parser b -> Parser [a]
manyTill p end = go
  where
    go = stopIf end [] $ liftA2 (:) p go
