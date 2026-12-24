module Main (main) where

import System.IO (hFlush, stdout)
import Data.List (stripPrefix)
import Evaluator (evaluator)
import Parser (parseLambda)
import qualified SKI

main :: IO ()
main = do
    putStrLn "Lambda Calculus Interpreter"
    putStrLn "Enter an expression, ':ski EXPR' to compile, or 'quit' to exit:"
    repl

repl :: IO ()
repl = do
    putStr "> "
    hFlush stdout
    exprStr <- getLine
    if exprStr == "quit"
        then putStrLn "Exiting..."
        else do
            case stripPrefix ":ski " exprStr of
                Just source -> case parseLambda source of
                    Left err -> print err
                    Right term -> putStrLn $ "SKI: " ++ SKI.pretty (SKI.compile term)
                Nothing -> putStrLn $ "Result: " ++ evaluator exprStr
            repl

-- evaluateExpression :: String -> String
-- evaluateExpression exprStr =
--     case evaluator exprStr of
--         Left err -> "Error: " ++ show err
--         Right result -> result

-- parseAndEvaluate :: String -> Either String String
-- parseAndEvaluate exprStr =
--     case parseLambda exprStr of
--         Left err -> Left $ "Parsing error: " ++ show err
--         Right expr -> Right $ evaluator expr
