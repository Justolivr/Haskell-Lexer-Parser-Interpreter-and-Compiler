module Parser (parseExpression) where

import Syntax
import Lexer.Token

-- A parser takes tokens and gives back what it built plus the unused tokens, or an error message
type Parser a = [Token] -> Either String (a, [Token])

-- Function to Parse whole function
parseExpr :: [Token] -> Either String Expr
parseExpr tokens = do
    (expr, rest) <- {- expression needs to be made-} tokens
    case rest of
        [Token Eof _] -> Right expr
        _ -> expected "an operator" rest

-- (+) and (-)
expression :: Parser Expr
expression = leftToRight {- Need function to go from left to right-} term operator
    where
        operator Plus = Just Add
        operator Minus = Just Subtract
        operator _ = Nothing

-- Read pieces joined by operators, grouping from the left to the right
leftToRight :: Parser Expr -> (Kind -> Maybe BinOp) -> Parser Expr
leftToRight piece operator tokens = do
    (first, rest) <- piece tokens
    loop first rest
    where
        loop left (Token k _ : rest)
            | Just op <- operator k = do
                (right, after) <- piece rest
                loop (Binary op left right) after
        loop left rest = Right (left, rest)