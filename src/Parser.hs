module Parser (Parser, parse, pProgram) where

import Control.Applicative
import Data.Char
import Syntax

newtype Parser a = Parser { parse :: String -> [(a, String)] }

instance Functor Parser where
    fmap f (Parser p) = Parser $ \s -> [(f a, s') | (a, s') <- p s]

instance Applicative Parser where
    pure a = Parser $ \s -> [(a, s)]
    (Parser p1) <*> (Parser p2) = Parser $ \s -> [(f a, s'') | (f, s') <- p1 s, (a, s'') <- p2 s']

instance Monad Parser where
    return = pure
    (Parser p) >>= f = Parser $ \s -> concat [parse (f a) s' | (a, s') <- p s]

instance Alternative Parser where
    empty = Parser (const [])
    (Parser p1) <|> (Parser p2) = Parser $ \s -> case p1 s of
        [] -> p2 s
        res -> res

sat :: (Char -> Bool) -> Parser Char
sat p = Parser $ \s -> case s of
    (c:cs) | p c -> [(c, cs)]
    _ -> []

char :: Char -> Parser Char
char c = sat (== c)

string :: String -> Parser String
string [] = return []
string (c:cs) = do { char c; string cs; return (c:cs) }

sep :: Parser ()
sep = many (sat isSpace) >> return ()

pVar :: Parser String
pVar = some (sat isAlphaNum)

pExpr :: Parser Expr
pExpr = pVarExpr <|> pLamExpr <|> pAppExpr

pVarExpr :: Parser Expr
pVarExpr = Var <$> pVar

pLamExpr :: Parser Expr
pLamExpr = do
    string "(\\"
    v <- pVar
    char '.'
    e <- pExpr
    char ')'
    return (Lambda v e)

pAppExpr :: Parser Expr
pAppExpr = do
    char '('
    e1 <- pExpr
    sep
    e2 <- pExpr
    char ')'
    return (App e1 e2)

pDef :: Parser (String, Expr)
pDef = do
    v <- pVar
    sep
    string ":="
    sep
    e <- pExpr
    return (v, e)

pProgram :: Parser ([(String, Expr)], Expr)
pProgram = do
    defs <- many (do { d <- pDef; sep; return d })
    e <- pExpr
    many (sat isSpace)
    return (defs, e)

