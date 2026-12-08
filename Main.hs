module Main where

import Text.Megaparsec

import Parse
import DeBrujin
import TypeInference
import Data.List (tail)
import GHC.Generics ((:.:)(unComp1))
import Text.Printf (vFmt)
import Debug.Trace (trace)
import Control.Monad.State

data Val = Numberv Int | RecClosure DeBrujinTerm [Val] deriving (Show, Eq)

eval :: [Val] -> DeBrujinTerm -> Either String Val
eval e tm = case tm of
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
main = case runParser mainp "" "let id = fun x -> x in id id" of
    Left err -> putStrLn (errorBundlePretty err)
    Right ex -> case runStateT (inference [] ex) 0 of
        Left err0 -> putStrLn err0
        Right r -> let r0 = unify (snd (fst r)) in 
            case r0 of
              Left err1 -> putStrLn err1
              Right sbst -> print $ appSubst (fst (fst r)) sbst
-- main = print $ runState (substNewVars (Forall "X" (Forall "Y" (Forall "Z" (SchemeFromType (TyArrow (TyVar "X") (TyArrow (TyVar "Y") (TyVar "Z")))))))) 0
-- main = print $ unify [(TyVar "X", TyArrow (TyVar "Y") (TyVar "Z")), (TyVar "X", TyArrow (TyVar "Z") (TyVar "W"))]
--main = case runParser mainp "" "let Z = fun f -> (fun x -> f (fun v -> x x v)) (fun x -> f (fun v -> x x v)) in \
--                                \let I = fun x -> x in \
--                                \let ifZero = fun n -> fun tbranch -> fun ebranch -> n (fun y -> ebranch) tbranch I in \
--                                \let succ = fun n -> fun f -> fun x -> f (n f x) in \
--                                \let pred = fun n -> fun f -> fun x -> n (fun g -> fun h -> h (g f)) (fun u -> x) (fun u -> u) in \
                               
--                                \Z (fun add -> fun a -> fun b -> ifZero a (fun x -> b) (fun x -> succ (add (pred a) b))) (fun f -> fun x -> f(f(f(x)))) (fun f -> fun x -> f (f(x))) (fun x -> x + 1) 0" of
--    Left err -> putStrLn (errorBundlePretty err)
--    Right ex -> print $ eval [] $ db [] ex
    
