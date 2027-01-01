module Parser.Parser (parseExpr) where

import Parser.Syntax
import Lexer.Token

-- A parser takes tokens and gives back what it built plus the unused tokens, or an error message
type Parser a = [Token] -> Either String (a, [Token])

-- Function to Parse whole function
parseExpr :: [Token] -> Either String Expr
parseExpr tokens = do
    (expr, rest) <- expression tokens
    case rest of
        [Token Eof _] -> Right expr
        _ -> expected "an operator" rest

-- (+) and (-)
expression :: Parser Expr
expression = leftToRight term operator
    where
        operator Plus = Just Add
        operator Minus = Just Subtract
        operator _ = Nothing
-- (*) and (/)
term :: Parser Expr
term = leftToRight unary operator
    where 
        operator Multiply = Just Times
        operator Divide = Just DividedBy
        operator _ = Nothing

-- To distinguish negative numbers (via the -)
unary :: Parser Expr
unary (Token Minus _ : rest) = do
    (expr, after) <- unary rest
    Right (Negate expr, after)
unary tokens = primary tokens

-- Numbers and brackets
primary :: Parser Expr
primary (Token (Number n) _ : rest) = Right (Num n, rest)
primary (Token LeftParen _ : rest) = do
    (expr, after) <- expression rest
    case after of
        Token RightParen _ : final -> Right (expr, final)
        _ -> expected "')'" after
primary tokens = expected "a number or '('" tokens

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

-- to build error messages if we get stuck on a token
expected :: String -> [Token] -> Either String a 
expected wanted tokens = case tokens of
    Token Eof ln : _ -> problem ln "the program ended"
    Token k ln : _ -> problem ln ("found " ++ show k) -- missing space
    [] -> Left ("Expected " ++ wanted ++ " but there were no tokens")
    where
        problem ln found = 
            Left ("Line " ++ show ln ++ ": expected " ++ wanted ++ " but " ++ found)