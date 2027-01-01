module Interpreter.Interpreter (eval) where

import Parser.Syntax

-- use string as some sums have no answer
eval :: Expr -> Either String Double
eval exp = case exp of
    Num n -> Right n -- num is answer, so return number
    Negate inner -> do -- if it has a minus, work out the number inside, then flip the bit.
        value <- eval inner
        Right (negate value) -- Haskell uses negate to flip 
    Binary op left right -> do -- works out both sides, then combines them
        leftVal <- eval left
        rightVal <- eval right
        applyOp op leftVal rightVal
--combines 2 numbers and an operator
applyOp :: BinOp -> Double -> Double -> Either String Double
applyOp Add a b = Right (a + b)
applyOp Subtract a b = Right (a - b)
applyOp Times a b = Right (a * b)
applyOp DividedBy _ 0 = Left "Cannot divide by zero" -- must be done first as Haskell uses the first one that matches.
applyOp DividedBy a b = Right (a / b)