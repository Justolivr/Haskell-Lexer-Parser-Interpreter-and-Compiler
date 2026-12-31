module Main (main) where

import Lexer.Lexer (tokenise)
import System.Exit (exitFailure)
import Lexer.Token

tests :: [(String, Either String [Kind])]
tests =
  [ ( "let x = 2 + 3 * 4;"
    , Right [KwLet, Identifier "x", Equals, Number 2, Plus, Number 3, Multiply, Number 4, Semicolon, Eof]
    )
  , ("letter", Right [Identifier "letter", Eof])
  , ("a == b", Right [Identifier "a", DoubleEquals, Identifier "b", Eof])
  , ("! != < <= > >=", Right [Not, NotEquals, Less, LessEquals, Greater, GreaterEquals, Eof])
  , ("3.14", Right [Number 3.14, Eof])
  , ("// hello", Right [Eof])
  , ("6 / 2", Right [Number 6, Divide, Number 2, Eof])
  , ("\"hi there\"", Right [Text "hi there", Eof])
  , ("", Right [Eof])
  , ("let x = 1;\n@", Left "Line 2: unexpected char '@'")
  , ("\"oops", Left "Line 1: string is missing its closing quote")
  ]

main :: IO ()
main = case [(source, actual) | (source, expected) <- tests
                              , let actual = map kind <$> tokenise source
                              , actual /= expected] of
  [] -> putStrLn ("All " ++ show (length tests) ++ " tests passed")
  failures -> do
    mapM_ (\(source, actual) -> putStrLn ("FAILED: " ++ source ++ "\n  got: " ++ show actual)) failures
    exitFailure