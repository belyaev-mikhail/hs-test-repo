{-# LANGUAGE InstanceSigs #-}
module Part4.Tasks where

import           Util (notImplementedYet)

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a
infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
    reverse (reversed lst)
    where reversed REmpty         = []
          reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist = foldl (:<) REmpty

-- Реализуйте все представленные ниже классы (см. тесты)
instance Show a => Show (ReverseList a) where
    show x = '[' : impl x ++ "]"
        where
            impl REmpty               = ""
            impl (REmpty :< x)        = show x
            impl (rest@(_ :< _) :< x) = (impl rest) ++ ',':show x
instance Eq a => Eq (ReverseList a) where
    (==) REmpty REmpty       = True
    (==) (_ :< _) REmpty     = False
    (==) REmpty (_ :< _)     = False
    (==) (as :< a) (bs :< b) = a == b && as == bs
instance Semigroup (ReverseList a) where
  (<>) REmpty x     = x
  (<>) x REmpty     = x
  (<>) as (bs :< b) = as <> bs :< b

instance Monoid (ReverseList a) where
  mempty = REmpty
instance Functor ReverseList where
    fmap _ REmpty    = REmpty
    fmap f (xs :< x) = fmap f xs :< f x
instance Applicative ReverseList where
    pure = (REmpty :<)
    (<*>) REmpty _     = REmpty
    (<*>) _ REmpty     = REmpty
    (<*>) (fs :< f) xs = (fs <*> xs) <> (fmap f xs)
instance Monad ReverseList where
    (>>=) REmpty _    = REmpty
    (>>=) (xs :< x) f = (xs >>= f) <> f x
