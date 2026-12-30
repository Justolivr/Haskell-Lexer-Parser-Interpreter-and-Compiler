module Token (Token(..)) where -- Name is Token and lists what other files can use when they import Token.

data Token = Token -- Data creates new type
    { 
        line :: Int -- Constructor 
                    -- :: means it has the type 
                    -- line used for Error Messages
    }
    deriving (Show, Eq) -- Show turns value into text
                        -- Eq lets you compare results.