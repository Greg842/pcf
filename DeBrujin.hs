module DeBrujin where

import Parse
import Data.List (findIndex)

data DeBrujinTerm = Idx' Int
          | Number' Int
          | Add' DeBrujinTerm DeBrujinTerm
          | Sub' DeBrujinTerm DeBrujinTerm
          | Mul' DeBrujinTerm DeBrujinTerm
          | Div' DeBrujinTerm DeBrujinTerm
          | App' DeBrujinTerm DeBrujinTerm
          | Fixfun' DeBrujinTerm
          | Ifz' DeBrujinTerm DeBrujinTerm DeBrujinTerm
          | Let' DeBrujinTerm DeBrujinTerm
          deriving (Show, Eq)

db :: [String] -> Expr -> DeBrujinTerm
db env (Variable s) = case findIndex (\x -> x == s) env of
                      Just p -> Idx' p
                      Nothing -> Idx' $ -1
db env (Number n) = Number' n
db env (Add t u) = Add' (db env t) (db env u)
db env (Sub t u) = Sub' (db env t) (db env u)
db env (Mul t u) = Mul' (db env t) (db env u)
db env (Div t u) = Div' (db env t) (db env u)
db env (App t u) = App' (db env t) (db env u)
db env (Fixfun f x t) = Fixfun' (db (x:f:env) t)
db env (Fun x t) = let f = foldl (++) "1" env in Fixfun' (db (x:f:env) t)
db env (Ifz t u v) = Ifz' (db env t) (db env u) (db env v)
db env (Let x t u) = Let' (db env t) (db (x:env) u)