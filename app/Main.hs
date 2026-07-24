module Main where

import System.IO
import Parser
import Evaluator
import Syntax

readPrg :: String -> Either String Expr
readPrg inp = case parse pProgram inp of
    [((defs, e), "")] -> Right (processDefs defs e)
    _                 -> Left "Parse error. Ensure exact syntax and matching parentheses."

repl :: IO ()
repl = do
    putStr "lambda> "
    hFlush stdout
    eof <- isEOF
    if eof
        then putStrLn "\nGoodbye."
        else do
            input <- getLine
            if input `elem` [":q", ":quit"]
                then putStrLn "Goodbye."
                else do
                    case readPrg input of
                        Left err -> putStrLn $ "Error: " ++ err
                        Right expr -> print (eval expr)
                    repl

main :: IO ()
main = do
    putStrLn "Lambda Calculus REPL"
    putStrLn "Type expressions like '((\\x.x) y)' to evaluate."
    putStrLn "Type ':quit' to exit."
    repl

    