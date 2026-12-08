{-# LANGUAGE FlexibleContexts #-}

module TypeInference where

import Data.List
import Control.Monad.State
import Control.Monad.Identity
import Parse

data Ty = TyVar String | TyNat | TyArrow Ty Ty 
                 deriving (Eq, Show)
data TyScheme = SchemeFromType Ty | Forall String TyScheme
                 deriving (Eq, Show)

type Substitution = [(String, Ty)]

type TyEqualitySystem = [(Ty, Ty)]

type Context = [(String, TyScheme)]

subst :: Ty -> String -> Ty -> Ty
subst TyNat _ _ = TyNat
subst (TyVar x) y t = if x == y then t else (TyVar x)
subst (TyArrow a b) y t = TyArrow (subst a y t) (subst b y t)

appSubst :: Ty -> Substitution -> Ty
appSubst t [] = t
appSubst t ((x, s):xs) = subst (appSubst t xs) x s

compSubsts :: Substitution -> Substitution -> Substitution
compSubsts s [] = s
compSubsts s ((x, t):xts) = ((x, appSubst t s):compSubsts s xts)

substInEqSystem :: TyEqualitySystem -> Substitution -> TyEqualitySystem
substInEqSystem [] _ = []
substInEqSystem ((t1, t2):es) s = ((appSubst t1 s, appSubst t2 s):substInEqSystem es s)

occurCheck :: Ty -> String -> Bool
occurCheck TyNat _ = False
occurCheck (TyVar x) y = x == y
occurCheck (TyArrow a b) y = (occurCheck a y) || (occurCheck b y)

unify :: TyEqualitySystem -> Either String Substitution
unify [] = Right []
unify ((s, t):c) = if s == t then unify c else case (s, t) of
                                                  (TyVar x, _) -> if occurCheck t x then
                                                                Left $ "Cannot unify " ++ (show s) ++ " with " ++ (show t)
                                                                else do 
                                                                    r <- unify (substInEqSystem c [(x, t)])
                                                                    return $ compSubsts r ([(x, t)])
                                                  (_, TyVar x) -> if occurCheck s x then
                                                                Left $ "Cannot unify " ++ (show s) ++ " with " ++ (show t)
                                                                else do 
                                                                    r <- unify (substInEqSystem c [(x, s)])
                                                                    return $ compSubsts r ([(x, s)]) 
                                                  (TyArrow s1 s2, TyArrow t1 t2) -> unify ((s1, t1):(s2, t2):c)
                                                  _ -> Left $ "Cannot unify " ++ (show s) ++ " with " ++ (show t)
                  
newVarGenerator :: State Int String
newVarGenerator = state $ \n -> ("?a" ++ (show n), n + 1)

substVar :: TyScheme -> String -> String -> TyScheme
substVar (SchemeFromType t) x y = SchemeFromType $ subst t x (TyVar y)
substVar (Forall x t) y z = Forall x (substVar t y z)

substNewVars :: TyScheme -> State Int Ty
substNewVars (SchemeFromType t) = state $ \n -> (t, n)
substNewVars (Forall x t) = do
    nvar <- newVarGenerator
    substNewVars (substVar t x nvar)

freeVars :: Ty -> [String]
freeVars (TyNat) = []
freeVars (TyVar x) = [x]
freeVars (TyArrow t1 t2) = (freeVars t1) ++ (freeVars t2)

occurCheckScheme :: TyScheme -> String -> Bool
occurCheckScheme (SchemeFromType t) x = occurCheck t x
occurCheckScheme (Forall y t) x = if x == y then False else occurCheckScheme t x

occurCheckContext :: Context -> String -> Bool
occurCheckContext c x = foldr (||) False (map (\(_, t) -> occurCheckScheme t x) c)

quantifyVars :: Context -> TyScheme -> [String] -> TyScheme
quantifyVars c t [] = t
quantifyVars c t (x:xs) = if occurCheckContext c x then quantifyVars c t xs 
                          else quantifyVars c (Forall x t) xs

findInContext :: Context -> String -> Maybe TyScheme
findInContext c x = lookup x c

toStateT :: State Int a -> StateT Int (Either String) a
toStateT st = StateT $ \s -> (Right (runState st s))

inference :: Context -> Expr -> StateT Int (Either String) (Ty, TyEqualitySystem)
inference c (Variable x) = case findInContext c x of
        Just s -> do
            t <- toStateT (substNewVars s)
            return (t, [])
        Nothing -> lift (Left $ "Variable not in scope: " ++ x)
inference c (App u v) = do
    (a, e) <- inference c v 
    (b, f) <- inference c u
    t <- toStateT newVarGenerator
    return (TyVar t, e ++ f ++ [(b, TyArrow a (TyVar t))])
inference c (Fun x u) = do
    t <- toStateT newVarGenerator
    (a, e) <- inference ((x, SchemeFromType (TyVar t)):c) u
    return (TyArrow (TyVar t) a, e)
inference c (Number n) = return (TyNat, [])
inference c (Add u v) = do
    (a, e) <- inference c v 
    (b, f) <- inference c u
    return (TyNat, e ++ f ++ [(a, TyNat), (b, TyNat)]) 
inference c (Sub u v) = do
    (a, e) <- inference c v
    (b, f) <- inference c u
    return (TyNat, e ++ f ++ [(a, TyNat), (b, TyNat)])
inference c (Mul u v) = do
    (a, e) <- inference c v 
    (b, f) <- inference c u
    return (TyNat, e ++ f ++ [(a, TyNat), (b, TyNat)])
inference c (Div u v) = do
    (a, e) <- inference c v
    (b, f) <- inference c u
    return (TyNat, e ++ f ++ [(a, TyNat), (b, TyNat)])
inference c (Ifz u v w) = do
    (a, e) <- inference c u 
    (b, f) <- inference c v
    (d, g) <- inference c w
    return (b, e ++ f ++ g ++ [(a, TyNat), (b, d)])
inference c (Fixfun func x u) = do
    t <- toStateT newVarGenerator
    (a, e) <- inference ((func, SchemeFromType (TyVar t)):c) (Fun x u)
    return (a, e ++ [(TyVar t, a)])
inference c (Let x u v) = do
    (a, e) <- inference c u 
    (b, f) <- inference ((x, quantifyVars c (SchemeFromType a) (freeVars a)):c) v
    return (b, e ++ f)