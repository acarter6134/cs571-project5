module Ast where

data Expr
  = Plus Expr Expr
  | Minus Expr Expr
  | Times Expr Expr
  | Div Expr Expr
  | Literal Float

eval :: Expr -> Float
eval (Plus left right) = eval left + eval right
eval (Minus left right) = eval left - eval right
eval (Times left right) = eval left * eval right
eval (Div left right) = eval left / eval right
eval (Literal val) = val

eq :: Expr -> Expr -> Bool
eq left right = eval left == eval right

-- Should eval to "5.0"
test1 = Plus (Literal 3.0) (Literal 2.0)

-- Should eval to "3.5"
test2 = Plus (Literal 3.0) (Div (Literal 1.0) (Literal 2.0))

-- Should eval to "15.5"
test3 = Plus (Times (Literal 3.0) (Literal 5.0)) (Div (Literal 1.0) (Literal 2.0))
