module Main where

import AST (line2ast, updateProgram)
import Compile (IR, ast2ir)
import Misc (Result (..))
import Parse (Token (..), value, values)
import System.Environment (getArgs)
import System.IO
import Text.Parsec (parse)

generateIR :: [(Int, Token)] -> Result [IR]
generateIR tokens = do
  ast <- mapM line2ast tokens
  ir <- concat <$> mapM ast2ir (updateProgram ast)
  Success ir

compileLines :: String -> String -> IO ()
compileLines content output = do
  case parse values "" content of
    Left err -> print err
    Right xs -> case generateIR xs of
      Success ir -> writeFile output $ foldr ((<>) . (\x -> show x <> "\n")) "" ir
      Error e -> putStrLn e

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path] -> do
      contents <- readFile path
      compileLines contents "out.ir"
    _ -> putStr "Could not resolve query"
