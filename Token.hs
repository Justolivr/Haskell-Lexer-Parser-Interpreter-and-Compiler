module Token (Kind(..), Token(..)) where -- Name is Token and lists what other files can use when they import Token. ADDED Kind as the kind of token.

data Kind
    -- Keywords created to avoid clashes in Haskell (like True)
    = KwLet | KwPrint | KwIf | KwElse | KwWhile | KwFunction | KwReturn | KwTrue | KwFalse
    | Number Double -- Values, that carry data
    | Text String
    | Identifier String
    | Plus | Minus | Multiply | Divide -- Operators
    | Equals | DoubleEquals | Not | NotEquals
    | Less | LessEquals | Greater | GreaterEquals
    | LeftParen | RightPaten | LeftBrace | RightBrace | Comma | Semicolon | Colon
    | Eof -- End of File
    deriving (Show, Eq)

data Token = Token -- Data creates new type
    {   kind :: Kind,
        line :: Int -- Constructor 
                    -- :: means it has the type 
                    -- line used for Error Messages
    }
    deriving (Show, Eq) -- Show turns value into text
                        -- Eq lets you compare results.