module Part4.Tasks where

import Util(notImplementedYet)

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
listToRlist list = 
    reversed (reverse list)
    where 
        reversed [] = REmpty
        reversed (head:tail) = (reversed tail) :< head

-- Реализуйте все представленные ниже классы (см. тесты)
instance (Show a) => Show (ReverseList a) where
    show REmpty = "[]"
    show revList = "[" ++ enteredString revList ++ "]"

enteredString :: (Show a) => ReverseList a -> String
enteredString REmpty = ""
enteredString (REmpty :< x) = show x
enteredString (init :< last) = enteredString init ++ "," ++ show last 
--show (REmpty :< 1 :< 2 :< 3 :< 4 :< 5)
--"[1,2,3,4,5]"

--тут определено только для классов которые могут быть сравнимы. 
-- иначе не знаю как сделать :-((
instance (Eq a) => Eq (ReverseList a) where
    REmpty == REmpty = True
    (init1 :< last1) == (init2 :< last2) =
        (last1 == last2) && (init1 == init2)
    _ == _ = False 


instance Semigroup (ReverseList a) where
    xs <> REmpty = xs
    xs <> (init :< last) = (xs <> init) :< last

instance Monoid (ReverseList a) where
    mempty = REmpty

instance Functor ReverseList where
    fmap _ REmpty = REmpty
    fmap f (init :< last) = fmap f init :< f last
instance Applicative ReverseList where
    pure x = REmpty :< x
    REmpty <*> _ = REmpty
    (fs :< f) <*> xs = (fs <*> xs) <> fmap f xs
instance Monad ReverseList where
    return = pure
    REmpty >>= _ = REmpty
    (xs :< x) >>= f = (xs >>= f) <> f x
