module Main where

import Text.Megaparsec

import Parse
import DeBrujin
import Data.List (tail)
import GHC.Generics ((:.:)(unComp1))
import Text.Printf (vFmt)
import Debug.Trace (trace)

data Val = Numberv Int | RecClosure DeBrujinTerm [Val] deriving (Show, Eq)

eval :: [Val] -> DeBrujinTerm -> Either String Val
eval e tm = case trace tm of
            Idx' p -> return (e !! p)
            Number' n -> return (Numberv n)
            Add' t u -> do
                p <- eval e t
                q <- eval e u
                case p of
                    Numberv n1 -> case q of
                                    Numberv n2 -> return $ Numberv (n1 + n2)
                                    _ -> Left "Value must be a number"
                    _ -> Left "Value must be a number"
            Sub' t u -> do
                p <- eval e t
                q <- eval e u
                case p of
                    Numberv n1 -> case q of
                                    Numberv n2 -> return $ Numberv (n1 - n2)
                                    _ -> Left "Value must be a number"
                    _ -> Left "Value must be a number" 
            Mul' t u -> do
                p <- eval e t
                q <- eval e u
                case p of
                    Numberv n1 -> case q of
                                    Numberv n2 -> return $ Numberv (n1 * n2)
                                    _ -> Left "Value must be a number"
                    _ -> Left "Value must be a number" 
            Div' t u -> do
                p <- eval e t
                q <- eval e u
                case p of
                    Numberv n1 -> case q of
                                    Numberv n2 -> return $ Numberv (n1 `div` n2)
                                    _ -> Left "Value must be a number"
                    _ -> Left "Value must be a number" 
            App' t u -> do
                w <- eval e u
                f <- eval e t
                case f of
                    RecClosure t' e' -> eval (w:f:e') t'
                    _ -> Left "Cannot apply a number to a value"
            Fixfun' t -> return (RecClosure t e)
            Ifz' t u v -> do
                p <- eval e t
                case p of 
                    Numberv n -> if n == 0 then eval e u else eval e v
                    _ -> Left "Value must be a number"
            Let' t u -> do
                w <- eval e t
                eval (w:e) u

main :: IO ()
main = case runParser mainp "" "(fixfun f x -> ifz x then 1 else x * f (x - 1)) 5" of
    Left _ -> putStrLn "An error occured"
    Right ex -> print $ eval [] $ db [] ex
    
