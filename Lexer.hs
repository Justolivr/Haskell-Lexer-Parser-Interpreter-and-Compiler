module Lexer (tokenise) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Token

-- tokenize turns a program into tokens
tokenise :: String -> Either String [Token]
tokenise = scan 1
