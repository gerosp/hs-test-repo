module Part2.Tasks where
    
import Util(notImplementedYet)
data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
infixl 6 |+|
(|+|) :: Term -> Term -> Term
(|+|) l r = BinaryTerm Plus l r
infixl 6 |-|
(|-|) :: Term -> Term -> Term
(|-|) l r = BinaryTerm Minus l r
infixl 7 |*|
(|*|) :: Term -> Term -> Term
(|*|) l r = BinaryTerm Times l r

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement (Variable cname) | varName==cname = replacement
                                                | otherwise= Variable cname

replaceVar varName replacement (IntConstant i) = IntConstant i

replaceVar varName replacement (BinaryTerm op lhs rhs) = BinaryTerm op (replaceVar varName replacement lhs ) (replaceVar varName replacement rhs)

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (BinaryTerm op lhs rhs) =
    case (evaluate lhs, evaluate rhs) of
        (IntConstant l, IntConstant r) ->
            IntConstant (apply op l r)
        (l, r) -> BinaryTerm op l r
  where
    apply Plus  = (+)
    apply Minus = (-)
    apply Times = (*)

evaluate t = t
