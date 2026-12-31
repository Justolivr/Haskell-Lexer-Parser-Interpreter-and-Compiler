module Lexer (tokenise) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Token

-- tokenize turns a program into tokens
tokenise :: String -> Either String [Token]
tokenise = scan 1

-- Scan scans the remaining text
scan :: Int -> String -> Either String [Token]
scan ln source = case source of
    [] -> Right [Token Eof ln]
    '\n' : rest -> scan (ln + 1) rest -- whitespace
    {-
        String is a list of Characters, so we need to split by character
        Take the first character, but only (|) if c is one element in the list next to it 
        In this case, we have a space, \t for tab and \r for a return.
        If it doesn't match, scan rest of list.
    -}
    ch : rest | ch `elem` " \t\r" -> scan ln rest 
    '/' : '/' : rest -> scan ln  -- if we have 2 slashes, then drop one?

    -- 2 character operations
    '=' : '=' : rest -> emit DoubleEquals rest 
    '!' : '=' : rest -> emit NotEquals rest
    '>' : '=' : rest -> emit GreaterEquals rest
    '<' : '=' : rest -> emit LessEquals rest

    -- 1 character operations
    '=' : rest -> emit Equals rest
    '!' : rest -> emit Not rest
    '>' : rest -> emit Greater rest
    '<' : rest -> emit Less rest
    '+' : rest -> emit Plus rest
    '-' : rest -> emit Minus rest
    '*' : rest -> emit Multiply rest
    '/' : rest -> emit Divide rest
    '(' : rest -> emit LeftParen rest
    ')' : rest -> emit RightParen rest
    '{' : rest -> emit LeftBrace rest
    '}' : rest -> emit RightBrace rest
    ',' : rest -> emit Comma rest
    ';' : rest -> emit Semicolon rest
    
    
