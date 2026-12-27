module Part4.Tasks where

import Util(notImplementedYet)
import Data.Aeson.Encoding (value)

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a
infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
    reverse (reversed lst)
    where reversed REmpty = []
          reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist lst = foldl' (:<) REmpty lst

-- Реализуйте все представленные ниже классы (см. тесты)
instance (Show a) => Show (ReverseList a) where
    showsPrec = notImplementedYet
    show rl = "[" ++ contents rl ++ "]" 
        where
            contents REmpty             = ""
            contents (REmpty :< last)   = show last
            contents (init :< last)     = contents init ++ "," ++ show last

instance (Eq a) => Eq (ReverseList a) where
    REmpty == REmpty = True

    (init1 :< last1) == (init2 :< last2) 
        = last1 == last2 && init1 == init2

    _ == _ = False

instance Semigroup (ReverseList a) where
    left <> REmpty = left
    
    left <> (init :< last) = (left <> init) :< last

-- монойд не может быть без полугруппы т.к. реализует её тайпкласс
-- расширяя её нейтральным эл-ом
instance Monoid (ReverseList a) where
    mempty = REmpty

instance Functor ReverseList where
    fmap f REmpty = REmpty
    
    fmap f (init :< last) = fmap f init :< f last

instance Applicative ReverseList where
    pure x = REmpty :< x

    REmpty <*> values = REmpty
    
    (functions :< f) <*> values = (functions <*> values) <> fmap f values


instance Monad ReverseList where
    REmpty >>= f = REmpty

    (init :< last) >>= f =
        (init >>= f) <> f last
