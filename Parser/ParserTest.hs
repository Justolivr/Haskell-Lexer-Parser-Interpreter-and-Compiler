
module Main (main) where
 
import Lexer.Lexer (tokenise)
import Parser.Parser (parseExpr)
import Parser.Syntax
import System.Exit (exitFailure)
 
tests :: [(String, Either String Expr)]
tests =
  [ ("5", Right (Num 5))
  , ("2 + 3 * 4", Right (Binary Add (Num 2) (Binary Times (Num 3) (Num 4))))
  , ("2 * 3 + 4", Right (Binary Add (Binary Times (Num 2) (Num 3)) (Num 4)))
  , ("(2 + 3) * 4", Right (Binary Times (Binary Add (Num 2) (Num 3)) (Num 4)))
  , ("10 - 3 - 2", Right (Binary Subtract (Binary Subtract (Num 10) (Num 3)) (Num 2)))
  , ("8 / 4 / 2", Right (Binary DividedBy (Binary DividedBy (Num 8) (Num 4)) (Num 2)))
  , ("-5", Right (Negate (Num 5)))
  , ("2 - -3", Right (Binary Subtract (Num 2) (Negate (Num 3))))
  , ("-(1 + 2)", Right (Negate (Binary Add (Num 1) (Num 2))))
  , ("2 +", Left "Line 1: expected a number or '(' but the program ended")
  , ("(2 + 3", Left "Line 1: expected ')' but the program ended")
  , ("2 3", Left "Line 1: expected an operator but found Number 3.0")
  , ("", Left "Line 1: expected a number or '(' but the program ended")
  ]
 
main :: IO ()
main = case [(source, actual) | (source, wanted) <- tests
                              , let actual = tokenise source >>= parseExpr
                              , actual /= wanted] of
  [] -> putStrLn ("All " ++ show (length tests) ++ " tests passed")
  failures -> do
    mapM_ (\(source, actual) -> putStrLn ("FAILED: " ++ source ++ "\n  got: " ++ show actual)) failures
    exitFailure