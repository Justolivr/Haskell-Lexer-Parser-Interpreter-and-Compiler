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

    -- need to handle token that are more than one or two characters
    {- quote means some text is starting -> read until closing quote
       digit means number -> read until digits run out. Allow one decimal point
       letter or underscore means word -> reads a whole word
       anything else isnt part of language -}
    
    '"' : rest -> case break (`elem` "\"\n") rest of (text, '"' : after) -> emit (Text text) after _ -> failWith "string is missing the closing quote"
    c : _ | isDigit c ->
                let (number, rest) = splitNumber source
                in emit (Number (read number)) rest
          | isWordStart c ->
                let (word, rest) = split isWordChar source
                in emit (kwIdentifier word) rest
          | otherwise -> failWith ("unexpected char '" ++ [c] ++ "'" )
        where
            -- put one token in front of whatever
            emit k rest = (token k ln :) <$> scan ln rest
            failWith message = Left ("Line " ++ show ln ++ ":" ++ message)

    -- need function to split numbers off the front (including if it has a decimal point)
    splitNumber :: String -> (String, String)
    splitNumber source = case split isDigit source of (whole, '.' : rest@(d : _)) | isDigit d ->
        let (decimals, after) = split isDigit rest
        in (whole ++ "." ++ decimals, after)
    result -> result

    -- need function to identify words like if, else, etc or any other identifiers.
    kwIdentifier :: String -> Kind
    kwIdentifier word = case word of 
        "let" -> KwLet
        "print" -> KwPrint
        "if" -> KwIf
        "else" -> KwElse
        "while" -> KwWhile
        "function" -> KwFunction
        "return" -> KwReturn
        "true" -> KwTrue
        "false" -> KwFalse
        _ -> Identifier word

    isWordStart :: Char -> Bool -- to check what the start of the word is
    isWordStart c = isAsciiLower c || isAsciiUpper c || c == '_'

    isWordChar :: Char -> Bool -- check if character is a character or a digit
    isWordChar c = isWordStart c || isDigit c
    
    
