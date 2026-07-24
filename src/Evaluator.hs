module Evaluator (eval, processDefs) where

import Control.Monad.State
import Syntax

fv :: Expr -> [Symbol]
fv (Var x) = [x]
fv (App e1 e2) = fv e1 ++ fv e2
fv (Lambda x e) = filter (/= x) (fv e)

sub :: Symbol -> Expr -> Expr -> State Int Expr
sub x val (Var y)
    | x == y    = return val
    | otherwise = return (Var y)
sub x val (App e1 e2) = do
    e1' <- sub x val e1
    e2' <- sub x val e2
    return (App e1' e2')
sub x val (Lambda y e)
    | x == y = return (Lambda y e)
    | y `elem` fv val = do
        i <- get
        put (i + 1)
        let z = "a" ++ show i
        e1 <- sub y (Var z) e
        e2 <- sub x val e1
        return (Lambda z e2)
    | otherwise = do
        e' <- sub x val e
        return (Lambda y e')

reduceStep :: Expr -> State Int (Expr, Bool)
reduceStep (Var x) = return (Var x, False)
reduceStep (App (Lambda x e1) e2) = do
    res <- sub x e2 e1
    return (res, True)
reduceStep (App e1 e2) = do
    (e1', b1) <- reduceStep e1
    if b1
        then return (App e1' e2, True)
        else do
            (e2', b2) <- reduceStep e2
            if b2
                then return (App e1 e2', True)
                else return (App e1 e2, False)
reduceStep (Lambda x e) = do
    (e', b) <- reduceStep e
    return (Lambda x e', b)

evalLoop :: Expr -> State Int Expr
evalLoop e = do
    (e', changed) <- reduceStep e
    if changed 
        then evalLoop e' 
        else return e

eval :: Expr -> Expr
eval e = evalState (evalLoop e) 0

subst :: String -> Expr -> Expr -> Expr
subst n v (Var x) = if x == n then v else Var x
subst n v (App e1 e2) = App (subst n v e1) (subst n v e2)
subst n v (Lambda x e) = if x == n then Lambda x e else Lambda x (subst n v e)

processDefs :: [(String, Expr)] -> Expr -> Expr
processDefs [] e = e
processDefs ((k, v):ds) e = processDefs (map (\(k', v') -> (k', subst k v v')) ds) (subst k v e)

