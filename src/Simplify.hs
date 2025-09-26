module Simplify where
-- Write all of your code in this file!

import Expr
import Poly

--------------------------------------------------------------------------------
-- * Task 1
-- Define add, which adds 2 expressions together without introducing
-- any 'junk'.

add :: Expr -> Expr -> Expr
add expr (NumLit 0) = expr
add (NumLit 0) expr = expr
add (NumLit a) (NumLit b) = NumLit (a + b)
add expr1 expr2
    | expr1 == expr2 = Op MulOp (NumLit 2) expr1
    | otherwise = Op AddOp expr1 expr2

--------------------------------------------------------------------------------
-- * Task 2
-- Define mul, which multiplies 2 expressions together without introducing
-- any 'junk'.

mul :: Expr -> Expr -> Expr
mul (NumLit 0) expr = NumLit 0
mul expr (NumLit 0) = NumLit 0
mul (NumLit 1) expr = expr
mul expr (NumLit 1) = expr
mul (NumLit a) (NumLit b) = NumLit (a * b)
-- mul (NumLit a) expr = Op MulOp (NumLit a) expr
-- mul expr (NumLit a) = Op MulOp (NumLit a) expr
mul (ExpX a) (ExpX b) = ExpX (a + b)
mul expr1 expr2 = Op MulOp expr1 expr2

--------------------------------------------------------------------------------
-- * Task 3
-- Define addAll, which adds a list of expressions together into
-- a single expression without introducing any 'junk'.

addAll :: [Expr] -> Expr
addAll = foldr add (NumLit 0)

--------------------------------------------------------------------------------
-- * Task 4
-- Define mulAll, which multiplies a list of expressions together into
-- a single expression without introducing any 'junk'.

mulAll :: [Expr] -> Expr
mulAll = foldr mul (NumLit 1)

--------------------------------------------------------------------------------
-- * Task 5
-- Define exprToPoly, which converts an expression into a polynomial.

exprToPoly :: Expr -> Poly
exprToPoly (NumLit 0) = listToPoly []
exprToPoly (NumLit a) = listToPoly [a]
exprToPoly (ExpX a) = listToPoly (1 : replicate a 0)
exprToPoly (Op MulOp a b) = mulPoly (exprToPoly a) (exprToPoly b)
exprToPoly (Op AddOp a b) = addPoly (exprToPoly a) (exprToPoly b)

--------------------------------------------------------------------------------
-- * Task 6
-- Define polyToExpr, which converts a polynomial into an expression.

polyToExpr :: Poly -> Expr
polyToExpr exprs
    | polyToList exprs == [] = NumLit 0
    | length (polyToList exprs) == 1 = NumLit (head (polyToList exprs))
    | otherwise = add (mul (NumLit (head (polyToList exprs))) (ExpX (length (tail (polyToList exprs))))) (polyToExpr (listToPoly (tail (polyToList exprs))))

--------------------------------------------------------------------------------
-- * Task 7
-- Define a function which simplifies an expression by converting it to a
-- polynomial and back again.

simplify :: Expr -> Expr
simplify expr = polyToExpr (exprToPoly expr)

--------------------------------------------------------------------------------
