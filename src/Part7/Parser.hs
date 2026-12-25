module Part7.Parser where
import Control.Applicative (Alternative(..))
import Util (notImplementedYet)

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
  fmap f (Parser p) = Parser $ \s -> case p s of
    Left e       -> Left e
    Right (r, a) -> Right (r, f a)

instance Applicative Parser where
  pure a = Parser $ \s -> Right (s, a)
  Parser pf <*> Parser pa = Parser $ \s -> case pf s of
    Left e         -> Left e
    Right (r, f)   -> case pa r of
      Left e        -> Left e
      Right (r', a) -> Right (r', f a)

instance Alternative Parser where
  empty = Parser $ const (Left "empty")
  Parser p1 <|> Parser p2 = Parser $ \s -> case p1 s of
    Left _ -> p2 s
    r      -> r

instance Monad Parser where
  Parser pa >>= f = Parser $ \s -> case pa s of
    Left e       -> Left e
    Right (r, a) -> runParser (f a) r

instance MonadFail Parser where
  fail msg = Parser $ const (Left msg)

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser $ \s -> case s of
  [] -> Right ([], ())
  _  -> Left "expected end of input"

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c = Parser $ \s -> case s of
  (x:xs) | x == c -> Right (xs, ())
  []              -> Left ("expected " ++ show c ++ ", got EOF")
  (x:_)           -> Left ("expected " ++ show c ++ ", got " ++ show x)

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser $ \s -> case s of
  (x:xs) -> Right (xs, x)
  []     -> Left "unexpected end of input"

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP ""     = pure ()
stringP (c:cs) = charP c *> stringP cs

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = sepBy1 p sepP <|> pure []

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = (:) <$> p <*> many (sepP *> p)

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def p = p <|> pure def