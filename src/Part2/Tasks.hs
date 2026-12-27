module Part2.Tasks where

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
(|+|) = BinaryTerm Plus 
infixl 6 |+|
(|-|) :: Term -> Term -> Term
(|-|) = BinaryTerm Minus
infixl 6 |-|
(|*|) :: Term -> Term -> Term
(|*|) = BinaryTerm Times
infixr 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement expression = 
  case expression of
    (IntConstant intValue)  -> IntConstant intValue 
    (Variable name)         -> if name == varName then replacement else Variable name
    (BinaryTerm op lhv rhv) -> BinaryTerm op (replaceVar varName replacement lhv) (replaceVar varName replacement rhv) 

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate expr = 
  case expr of
    (IntConstant val)       -> IntConstant val 
    (Variable var)          -> Variable var 
    (BinaryTerm op lhv rhv) ->
      let elhv = evaluate lhv 
          erhv = evaluate rhv
      in case (elhv, erhv) of 
        (IntConstant clhv, IntConstant crhv) ->
          case op of
            Plus  -> IntConstant (clhv + crhv)
            Minus -> IntConstant (clhv - crhv)
            Times -> IntConstant (clhv * crhv) 
        _ -> BinaryTerm op elhv erhv

