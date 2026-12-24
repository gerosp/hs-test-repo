{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE LambdaCase #-}

module Part7.Parser where

import Control.Applicative (Alternative (..))

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
  fmap f p = Parser $ \input -> do
    (t, x) <- runParser p input
    pure (t, (f x))

instance Applicative Parser where
  pure :: a -> Parser a
  pure x = Parser $ \input -> Right (input, x)
  (<*>) mf mx = do
    f <- mf
    x <- mx
    return (f x) 

instance Alternative Parser where
  (<|>) a b = Parser $ \input -> case runParser a input of 
    Right res -> Right res
    Left err -> case runParser b input of 
      Left "" -> Left err
      r -> r
  empty = fail ""

instance Monad Parser where
   (>>=) a f  = Parser $ \input -> do
    (tx, x) <- runParser a input
    runParser (f x) tx 

instance MonadFail Parser where
  fail msg = Parser $ \_ -> Left msg

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser $ \case
  "" -> Right ("", ())
  _ -> Left "Expected EOF"

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c = do
  x <- anyCharP
  if x == c then pure () else fail ("Expected " ++ show c)

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser $ \case
  (c : ts) -> Right (ts, c)
  "" -> Left "Nothing to take"

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP [] = pure ()
stringP (s:xs) = (charP s *> stringP xs)

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = optional [] (sepBy1 p sepP)

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = (:) <$> p <*> many (sepP *> p)

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def p = p <|> pure def



skipMany :: Parser a -> Parser ()
skipMany p = () <$ many p

satisfyP :: (Char -> Bool) -> Parser Char
satisfyP predicate = do
  c <- anyCharP
  if predicate c then pure c else fail ("Unexpected " ++ show c)
