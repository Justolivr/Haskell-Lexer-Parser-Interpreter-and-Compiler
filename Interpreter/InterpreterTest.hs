module Main (main) where

import Interpreter.Interpreter (eval)
import Lexer.Lexer (tokenise)
import Parser.Parser (parseExpr)
import System.Exit (exitFailure)

-- Run all three stages, one after another.
-- WHY >>= ? It means "if that worked, pass the result to the next stage".
-- If any stage fails, the rest are skipped and we get that stage's error.
calculate :: String -> Either String Double
calculate source = tokenise source >>= parseExpr >>= eval

-- WHY test from text, not from a hand-made tree? It's easier to read, and it
-- checks that the three stages work together.
tests :: [(String, Either String Double)]
tests =
  [ ("5", Right 5)
  , ("1 + 2", Right 3)
  , ("2 + 3 * 4", Right 14)      -- * before +
  , ("(2 + 3) * 4", Right 20)    -- brackets first
  , ("10 - 3 - 2", Right 5)      -- left to right
  , ("8 / 4 / 2", Right 1)       -- left to right
  , ("7 / 2", Right 3.5)         -- division keeps decimals
  , ("-5 + 2", Right (-3))
  , ("2 - -3", Right 5)
  , ("-(1 + 2)", Right (-3))
  , ("0 / 5", Right 0)           -- 0 on the left is fine
  , ("1 / 0", Left "Cannot divide by zero")
  , ("1 / (2 - 2)", Left "Cannot divide by zero")   -- 0 that has to be worked out
  , ("1 + 2 / 0", Left "Cannot divide by zero")     -- the error passes up the tree
  , ("2 +", Left "Line 1: expected a number or '(' but the program ended") -- parser error
  , ("2 @ 3", Left "Line 1: unexpected char '@'")                     -- lexer error
  ]

-- Keep only the tests whose actual answer isn't the one we wanted
main :: IO ()
main = case [(source, actual) | (source, wanted) <- tests
                              , let actual = calculate source
                              , actual /= wanted] of
  [] -> putStrLn ("All " ++ show (length tests) ++ " tests passed")
  failures -> do
    mapM_ (\(source, actual) -> putStrLn ("FAILED: " ++ source ++ "\n  got: " ++ show actual)) failures
    exitFailure