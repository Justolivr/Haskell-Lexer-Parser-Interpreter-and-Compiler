module Main (main) where

import Lexer.Lexer (tokenise)
import System.Environment (getArgs)
import System.Exit (die)
import Lexer.Token (Token (..))

main :: IO ()
main = do
  args <- getArgs -- (<-) gets result out of IO step
  case args of
    [path] -> do
      source <- readFile path
      either die (mapM_ printToken) (tokenise source)
    _ -> die "Usage: ./spl <file.spl>"

printToken :: Token -> IO ()
printToken token =
  putStrLn ("line " ++ show (line token) ++ ": " ++ show (kind token))