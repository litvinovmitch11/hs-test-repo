module Part5.Tasks where

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f init [] = init
myFoldl f init (h:t) = myFoldl f (f init h) t 

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f init [] = init
myFoldr f init (h:t) = f h (myFoldr f init t)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f = myFoldr f_concat [] where
  f_concat arg init = f arg : init

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f = myFoldr (<>) [] . myMap f

myConcat :: [[a]] -> [a]
myConcat = myFoldr (<>) [] 

myReverse :: [a] -> [a]
myReverse = myFoldl (\l -> (:l)) []

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = myFoldr (\x l -> (if p x then x:l else l)) []

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p = myFoldr (\x (l, r) -> (if p x then (x:l, r) else (l, x:r))) ([], [])

