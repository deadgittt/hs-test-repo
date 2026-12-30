module Part7.Tests where

import Control.Applicative (empty, (<|>))
import Data.Either (isLeft)
import Part7.Lang
import Part7.Parser
import Test.Tasty.HUnit


-- тесты тайпклассов
unit_functor = do
    runParser ((== '7') <$> anyCharP) "7xyz" @?= Right ("xyz", True)
    assertBool "ожидался символ" (isLeft (runParser ((== '7') <$> anyCharP) ""))

unit_applicative = do
    runParser (pure False) "tail" @?= Right ("tail", False)
    let reversedPair = (\a b -> [b, a]) <$> anyCharP <*> anyCharP
    runParser reversedPair "cat" @?= Right ("t", "ac")
    assertBool "ожидалось два символа"
        (isLeft (runParser reversedPair "c"))

unit_alternative :: Assertion
unit_alternative = do
    let choice = (True <$ stringP "cat") <|> (False <$ stringP "car")
    runParser choice "car!" @?= Right ("!", False)

unit_monad = do
    let triple = anyCharP >>= \c -> stringP [c, c] *> pure c
    runParser triple "mmm!" @?= Right ("!", 'm')
    assertBool "ожидались три одинаковых символа" (isLeft (runParser triple "mmn"))
    runParser (fail "нет значения" >> triple) "mmm" @?= Left "нет значения"

unit_functorLaws = do
    let run p = map (runParser p) ["5rest", ""]
        charCode = fromEnum <$> anyCharP
    run (fmap id charCode) @?= run charCode
    run (fmap ((+ 3) . (* 2)) charCode) @?= run (fmap (+ 3) (fmap (* 2) charCode))

unit_applicativeLaws = do
    let run p = map (runParser p) ["ijk!", "ij", ""]
        u = (+ 10) <$ charP 'i'
        v = (* 2) <$ charP 'j'
        w = fromEnum <$> anyCharP
    run (pure id <*> w) @?= run w
    run (pure even <*> pure (8 :: Int)) @?= run (pure (even (8 :: Int)))
    run (u <*> pure (7 :: Int)) @?= run (pure ($ (7 :: Int)) <*> u)
    run (pure (.) <*> u <*> v <*> w) @?= run (u <*> (v <*> w))

unit_alternativeLaws = do
    let run p = map (runParser p) ["yes!", "no!", "maybe!", "?"]
        a = True <$ stringP "yes"
        b = False <$ stringP "no"
        c = True <$ stringP "maybe"
    run (empty <|> a) @?= run a
    run (a <|> empty) @?= run a
    run ((a <|> b) <|> c) @?= run (a <|> (b <|> c))

unit_monadLaws = do
    let run p = map (runParser p) ["zzzz!", "zz", ""]
        f c = c <$ charP c
        g c = stringP [c, c] *> pure [c]
    run (pure 'z' >>= f) @?= run (f 'z')
    run (anyCharP >>= pure) @?= run anyCharP
    run ((anyCharP >>= f) >>= g) @?= run (anyCharP >>= (\x -> f x >>= g))
    run (fail "сбой" >>= f) @?= run (fail "сбой" :: Parser Char)


-- тесты реализованных комбинаторов
unit_combinators = do
    let item = (9 :: Int) <$ stringP "ok"
    runParser (sepBy item (charP ';')) "ok;ok;stop" @?= Right (";stop", [9, 9])
    runParser (sepBy item (charP ';')) "" @?= Right ("", [])
    assertBool "sepBy1 требует хотя бы один элемент" (isLeft (runParser (sepBy1 item (charP ';')) ""))
    runParser (optional '?' ('!' <$ charP '!')) "tail" @?= Right ("tail", '?')
    runParser (stringP "") "rest" @?= Right ("rest", ())
    runParser eofP "" @?= Right ("", ())
    assertBool "ожидался конец входа" (isLeft (runParser eofP "x"))


-- тесты парсера языка
-- небольшой кусочек с правилами языка из спеки
-- (в нем описано, как должны выглядеть корректные сущности языка):
-- https://www.bittorrent.org/beps/bep_0003.html#:~:text=happens%29%2E-,bencoding,alphanumerics%29%2E
unit_bencode = do
    parse "i-42e" @?= Right (BInteger (-42))
    parse "4:spam" @?= Right (BString "spam")
    parse "0:" @?= Right (BString "")
    parse "2:\209\143" @?= Right (BString "\209\143")
    parse "le" @?= Right (BList [])
    parse "lli1eee" @?= Right (BList [BList [BInteger 1]])
    parse "de" @?= Right (BDict [])
    parse "d1:ali1ee1:b4:spame" @?=
        Right (BDict [("a", BList [BInteger 1]), ("b", BString "spam")])

unit_invalidBencode = mapM_ check
    [ "", "ie", "i03e", "i-0e", "4:spa", "04:spam", "li1e"
    , "di1ei2ee", "d1:bi1e1:ai2ee", "d1:ai1e1:ai2ee", "i1eREST", "1:\256"
    ]
    where check input = assertBool ("ожидалась ошибка для " ++ show input) (isLeft (parse input))
