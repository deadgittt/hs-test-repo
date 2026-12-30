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
  fmap f pOriginal = Parser pResult
    where
      pResult input =
        case runParser pOriginal input of
          Left err          -> Left err
          Right (rest, val) -> Right (rest, f val)

instance Applicative Parser where
  pure val = Parser pPure
    where
      pPure input = Right (input, val)

-- parserFunc <*> anyCharP <*> anyCharP 
  (<*>) pFunction pValue = Parser parseBoth
    where
      parseBoth input =
        case runParser pFunction input of
          Left err         -> Left err
          Right (rest', f) ->
            case runParser pValue rest' of
              Left err            -> Left err
              Right (rest'', val) -> Right (rest'', f val)

instance Alternative Parser where
  (<|>) pLeft pRight = Parser pChosen
    where
      pChosen input =
        case runParser pLeft input of
          Right (rest', val') -> Right (rest', val')
          Left err' ->
            case runParser pRight input of
              Right (rest'', val'') -> Right (rest'', val'')
              Left err'' -> Left (err' ++ err'')

  empty = Parser (\ _ -> Left "")

instance Monad Parser where
  (>>=) firstParser makeNext = Parser nextParser
    where
      nextParser input =
        case runParser firstParser input of
          Left err           -> Left err
          Right (rest, val) -> runParser (makeNext val) rest

instance MonadFail Parser where
  fail failMsg = Parser (\ _ -> Left failMsg)

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser isEof
  where 
    isEof []     = Right ("", ())
    isEof (x:xs) = Left "isEof: ожидалось, что строка уже закончилась"

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c = Parser parseExactOne
  where
    parseExactOne []     = Left "parseExactOne: ожидалась непустая строка"
    parseExactOne (x:xs)
      | x == c    = Right (xs, ())
      | otherwise = Left ("parseExactOne: ожидался конкретный символ")

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser parseOne
  where
    parseOne []     = Left "parseOne: ожидался символ"
    parseOne (x:xs) = Right (xs, x)

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP s
  | [] <- s      = pure ()
  | (x:xs) <- s  = charP x *> stringP xs

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = optional [] (sepBy1 p sepP)

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = (:) <$> p <*> (many (sepP *> p))

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def p = p <|> pure def
