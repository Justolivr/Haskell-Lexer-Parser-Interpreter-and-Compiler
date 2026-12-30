module Token (Token(..)) where

data Token = Token
    { 
        line :: Int
    }
    deriving (Show, Eq)