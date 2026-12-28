module Part4.Tasks where

import Util (notImplementedYet)

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a
infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
  reverse (reversed lst)
  where
    reversed REmpty = []
    reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist lst = foldl (:<) REmpty lst

-- Реализуйте все представленные ниже классы (см. тесты)
instance (Show a) => Show (ReverseList a) where
  show l =
    let join x = case x of
          REmpty -> ""
          (REmpty :< last') -> show last'
          (init' :< last') -> join init' ++ "," ++ show last'
     in "[" ++ join l ++ "]"

instance (Eq a) => Eq (ReverseList a) where
  REmpty == REmpty = True
  (init1 :< last1) == (init2 :< last2) = last1 == last2 && init1 == init2
  _ == _ = False

instance Semigroup (ReverseList a) where
  l <> REmpty = l
  l <> (r :< x) = (l <> r) :< x

instance Monoid (ReverseList a) where
  mempty = REmpty

instance Functor ReverseList where
  fmap f REmpty = REmpty
  fmap f (init :< last) = fmap f init :< f last

instance Applicative ReverseList where
  pure x = REmpty :< x

  REmpty <*> xs = REmpty
  (fs :< f) <*> xs = (fs <*> xs) <> fmap f xs

instance Monad ReverseList where
    REmpty >>= f = REmpty
    (xs :< x) >>= f = (xs >>= f) <> f x
