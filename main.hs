module Main where

import Control.Monad (foldM)
import Data.List (unfoldr)
import Data.Char (toLower)
import qualified Data.Map as M
import Text.Read (readMaybe)

data Op = Add | Sub | Mul | Div deriving (Show, Eq)

data Cmd = Push Double
         | PushVar String
         | Pop
         | Do Op
         deriving (Show, Eq)

data Expr = Lit Double
          | Var String
          | BinOp Op Expr Expr
          deriving (Show, Eq)

type Stack = [Double]
type Env = M.Map String Double
type VMState = (Stack, Env)

step :: VMState -> Cmd -> Either String VMState
step (s, e) (Push n)    = Right (n:s, e)
step (s, e) (PushVar x) = case M.lookup x e of
                            Just v  -> Right (v:s, e)
                            Nothing -> Left $ "Var not found: " ++ x
step (x:s, e) Pop       = Right (s, e)
step ([], _) Pop        = Left "Stack underflow"
step (y:x:s, e) (Do op) = case op of
                            Add -> Right (x + y : s, e)
                            Sub -> Right (x - y : s, e)
                            Mul -> Right (x * y : s, e)
                            Div -> if y == 0 then Left "Div by zero" else Right (x / y : s, e)
step _ (Do _)           = Left "Stack underflow op"


run env cmds = do
    (s, _) <- foldM step ([], env) cmds
    return s


parseCmd s = case words (map toLower s) of
    ["push", x] -> case readMaybe x of
                     Just n  -> Just (Push n)
                     Nothing -> Just (PushVar x)
    ["pop"]     -> Just Pop
    ["add"]     -> Just (Do Add)
    ["sub"]     -> Just (Do Sub)
    ["mul"]     -> Just (Do Mul)
    ["div"]     -> Just (Do Div)
    _           -> Nothing


parseProgram src = unfoldr extractor (lines src)
  where
    extractor [] = Nothing
    extractor (l:ls) = case parseCmd l of
                         Just c  -> Just (c, ls)
                         Nothing -> extractor ls

compile :: Expr -> [Cmd]
compile (Lit n)      = [Push n]
compile (Var x)      = [PushVar x]
compile (BinOp op l r) = compile l ++ compile r ++ [Do op]


main = do
    let env = M.fromList [("x", 3.0)]
    
    let rawCode = unlines [ "push 5", "push 4", "push x", "mul"
                          , "push 2", "push x", "push x", "mul", "mul"
                          , "add", "add" ]
    
    let prog1 = parseProgram rawCode
    print prog1
    print $ run env prog1

    let expr = BinOp Add 
                 (BinOp Add (Lit 5) (BinOp Mul (Lit 4) (Var "x")))
                 (BinOp Mul (Lit 2) (BinOp Mul (Var "x") (Var "x")))
    
    let prog2 = compile expr
    putStrLn "\ncompiled expression"
    print prog2
    print $ run env prog2
