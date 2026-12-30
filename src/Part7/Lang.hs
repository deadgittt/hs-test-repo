module Part7.Lang where
import Util (notImplementedYet)
import Part7.Parser
import Control.Applicative (some, many, (<|>))
import Data.Char (ord)

data Lang
    = BInteger Integer
    | BString String
    | BList [Lang]
    | BDict [(String, Lang)]
    deriving (Show, Eq)


satisfyP :: (Char -> Bool) -> Parser Char
satisfyP predicate = anyCharP >>= check
    where
        check c
            | predicate c = pure c
            | otherwise = fail "satisfyP: неподходящий символ"

digitP :: Parser Char
digitP = satisfyP (\c -> c >= '0' && c <= '9')

digitsP :: Parser String
digitsP = some digitP   -- some требует хотя бы один

integerP :: Parser Lang
integerP = do
    charP 'i'
    negative <- optional False (charP '-' *> pure True)
    digits <- digitsP
    charP 'e'

    let absoluteValue = read digits :: Integer
    -- по спеке ведущие нули запрещены, а также отрицательный ноль
    if (length digits > 1 && head digits == '0') ||
       (negative && digits == "0")
        then fail "integerP: ведущие нули или отрицательный ноль"
        else pure (BInteger (if negative then negate absoluteValue else absoluteValue))

takeExactly :: Integer -> Parser String
takeExactly n
    | n < 0 = fail "takeExactly: отрицательная длина"
    | n == 0 = pure ""
    | otherwise =
        (:) <$> anyCharP <*> takeExactly (n - 1)

-- помощничек возвращает обычную строку (обёрнутую в парсер)
byteStringP :: Parser String
byteStringP = do
    digits <- digitsP
    charP ':'

    if length digits > 1 && head digits == '0'
        then fail "byteStringP: ведущие нули в длине плохо"
        else takeExactly (read digits :: Integer)

-- возвращает bencode сущность (обёрнутую в парсер)
stringValueP :: Parser Lang
stringValueP = BString <$> byteStringP

-- общий парсер значения
valueP :: Parser Lang
valueP = integerP <|> stringValueP <|> listP <|> dictP

-- парсер списка
listP :: Parser Lang
listP = do
    charP 'l'
    values <- many valueP
    charP 'e'
    pure (BList values)


-- парсер пары словаря (помощник)
dictEntryP :: Parser (String, Lang)
dictEntryP = do
    key <- byteStringP
    value <- valueP
    pure (key, value)

-- парсер самого словаря
dictP :: Parser Lang
dictP = do
    charP 'd'
    entries <- many dictEntryP
    charP 'e'

    let keys = map fst entries

    if and (zipWith (<) keys (drop 1 keys))
        then pure (BDict entries)
        else fail "dictP: по спеке ключи в словаре должны идти в строго возрастающем порядке"


-- непосредственно сам общий парсер
parse :: String -> Either String Lang
parse input
    | any (\c -> ord c > 255) input =
        Left "parse: ожидаются байты с кодами 0 ... 255"
    | otherwise =
        case runParser (valueP <* eofP) input of
            Left err -> Left err
            Right (_, value) -> Right value