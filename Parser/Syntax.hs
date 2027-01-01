module Parser.Syntax (BinOp (..), Expr (..)) where

-- Binary Operator (e.g. 4 < 5)
data BinOp = Add | Subtract | Times | DividedBy
    deriving (Show, Eq)

-- Expression that contains other expressions
data Expr
    = Num Double
    | Negate Expr
    | Binary BinOp Expr Expr
    deriving (Show, Eq)