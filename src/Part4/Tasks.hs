module Part4.Tasks where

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
listToRlist = foldl (:<) REmpty 

-- Реализуйте все представленные ниже классы (см. тесты)
instance Show a => Show (ReverseList a) where
    showsPrec _ l s = show l ++ s
    show l = "[" ++ rshow l ++ "]" where
      rshow REmpty        = ""
      rshow (REmpty :< a) = show a
      rshow (t :< h)      = rshow t ++ "," ++ show h

instance Eq a => Eq (ReverseList a) where
    (==) REmpty REmpty     = True
    (==) REmpty r          = False
    (==) l REmpty          = False
    (==) (lt:<lh) (rt:<rh) = lh == rh && lt == rt
    (/=) l r = not (l == r)

instance Semigroup (ReverseList a) where
  l <> REmpty = l 
  l <> (rt:<rh) = (l <> rt) :< rh

instance Monoid (ReverseList a) where
  mempty = REmpty

instance Functor ReverseList where
  fmap f REmpty = REmpty
  fmap f (t:<h) = fmap f t :< f h

instance Applicative ReverseList where
  pure x = REmpty :< x
  REmpty <*> _ = REmpty
  (ft:<fh) <*> lst = (ft <*> lst) <> fmap fh lst

instance Monad ReverseList where
  REmpty >>= _ = REmpty
  (lt:<lh) >>= f = (lt >>= f) <> f lh

