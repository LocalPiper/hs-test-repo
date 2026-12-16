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
listToRlist lst =
    reversed lst
    where reversed [] = REmpty 
          reversed rlst = let h = last rlst
                              t = init rlst
                          in reversed t :< h

-- Реализуйте все представленные ниже классы (см. тесты)
instance Show a => Show (ReverseList a) where
    showsPrec _ REmpty = showString "[]"
    showsPrec _ lst = showString "[" . contents lst . showString "]"
      where
        contents REmpty = id
        contents (prefix :< x) =
            case prefix of
                REmpty -> shows x
                _ -> contents prefix . showChar ',' . shows x

instance Eq a => Eq (ReverseList a) where
    REmpty == REmpty = True
    (xs :< x) == (ys :< y) = x == y && xs == ys
    _ == _ = False
    x /= y = not (x == y)

instance Semigroup (ReverseList a) where
    x <> REmpty = x
    x <> (init :< last) = (x <> init) :< last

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
    (prefix :< x) >>= f = (prefix >>= f) <> f x
