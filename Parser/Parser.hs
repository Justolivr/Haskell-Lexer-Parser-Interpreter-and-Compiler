module Parser (parseExpression) where

import Syntax
import Lexer.Token

-- A parser takes tokens and gives back what it built plus the unused tokens, or an error message
type Parser a = [Token] -> Either String (a, [Token])

-- Function to Parse whole function