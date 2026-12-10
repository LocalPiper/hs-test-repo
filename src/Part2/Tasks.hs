module Part2.Tasks where

import Util(notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
(|+|) t1 t2 = BinaryTerm Plus t1 t2 
infixl 6 |+| 
(|-|) :: Term -> Term -> Term
(|-|) t1 t2 = BinaryTerm Minus t1 t2
infixl 6 |-|
(|*|) :: Term -> Term -> Term
(|*|) t1 t2 = BinaryTerm Times t1 t2
infixl 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement expression = 
    case expression of
        Variable varName' -> if varName == varName' then replacement else expression
        IntConstant _ -> expression
        BinaryTerm op lhv rhv -> BinaryTerm op (replaceVar varName replacement lhv) (replaceVar varName replacement rhv)

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate t = 
    case t of
        Variable _ -> t
        IntConstant _ -> t
        BinaryTerm op (IntConstant i1) (IntConstant i2) -> 
            case op of
                Plus -> IntConstant (i1 + i2)
                Minus -> IntConstant (i1 - i2)
                Times -> IntConstant (i1 * i2)
        BinaryTerm op t1 t2 -> 
            case (evaluate t1, evaluate t2) of
                (IntConstant i1, IntConstant i2) -> evaluate (BinaryTerm op (IntConstant i1) (IntConstant i2))
                (IntConstant i1, t2') -> BinaryTerm op (IntConstant i1) t2'
                (t1', IntConstant i2) -> BinaryTerm op t1' (IntConstant i2)
                (t1', t2') -> BinaryTerm op t1' t2'

