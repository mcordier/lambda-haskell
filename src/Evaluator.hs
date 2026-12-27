module Evaluator
    ( evaluator
    , normalize
    , isVal
    ) where

import Data.List (elemIndex, nub, delete)
import Control.Applicative ((<|>))
import Parser (Term(..), parseLambda)

type Info = Integer

type Context = [(String, Binding)]

data Binding = NameBind deriving Show

data NlTerm = NlVar Info Integer Integer
 | NlAbs Info String NlTerm
 | NlApp Info NlTerm NlTerm
 deriving (Show, Eq)

termToString :: Context -> NlTerm -> String
termToString ctx (NlAbs _ x t1) =
    let (x', ctx') = freshName x ctx 
    in "(LAMBDA " ++ x' ++ ". " ++ termToString ctx' t1 ++ ")"
termToString ctx (NlApp _ t1 t2) = termToString ctx t1 ++ " " ++ argument
    where
        argument = case t2 of
            NlApp {} -> "(" ++ termToString ctx t2 ++ ")"
            _ -> termToString ctx t2
termToString ctx (NlVar _ x _) = fst (getIndexElement ctx (fromIntegral x))

termShift :: Integer -> NlTerm -> NlTerm
termShift d t = 
    let
        walk :: Integer -> NlTerm -> NlTerm
        walk c (NlVar info x n) = 
            if x >= c then (NlVar info (x + d) (n + d)) else (NlVar info x (n + d))
        walk c (NlAbs info x t1) = NlAbs info x (walk (c + 1) t1)
        walk c (NlApp info t1 t2) = NlApp info (walk c t1) (walk c t2)

    in
        walk 0 t

termSubst :: Integer -> NlTerm -> NlTerm -> NlTerm
termSubst j s t =
    let
        walk :: Integer -> NlTerm -> NlTerm
        walk c (NlVar info x n) = 
            if x==j+c then termShift c s else NlVar info x n
        walk c (NlAbs info x t1) = NlAbs info x (walk (c+1) t1)
        walk c (NlApp info t1 t2) = NlApp info (walk c t1) (walk c t2)

    in
        walk 0 t

termSubstTop :: NlTerm -> NlTerm -> NlTerm
termSubstTop s t =
    termShift (-1) (termSubst 0 (termShift 1 s) t)

isVal :: NlTerm -> Bool 
isVal (NlAbs _  _  _) = True
isVal _ = False

type Step = NlTerm -> Maybe NlTerm

eval' :: Step
eval' (NlApp _ (NlAbs _ _ body) v) | isVal v = Just (termSubstTop v body)
eval' (NlApp i f t) | isVal f = NlApp i f <$> eval' t
eval' (NlApp i f t) = (\g -> NlApp i g t) <$> eval' f
eval' _ = Nothing

-- Leftmost outermost reduction, including under abstractions.
normalStep :: Step
normalStep (NlApp _ (NlAbs _ _ body) t) = Just (termSubstTop t body)
normalStep (NlApp i f t) =
    ((\g -> NlApp i g t) <$> normalStep f) <|> (NlApp i f <$> normalStep t)
normalStep (NlAbs i x t) = NlAbs i x <$> normalStep t
normalStep _ = Nothing

eval :: Step -> Int -> NlTerm -> Either String NlTerm
eval step fuel t = case step t of
    Nothing -> Right t
    Just t' | fuel > 0 -> eval step (fuel - 1) t'
            | otherwise -> Left "Step limit reached"

freeVars :: Term -> [String]
freeVars (Var x) = [x]
freeVars (Abstraction x body) = delete x (freeVars body)
freeVars (Application f t) = nub (freeVars f ++ freeVars t)

termToNlTerm :: Term -> Context -> NlTerm
termToNlTerm (Var x) ctx = case lookupIndex x ctx of
    Just index -> NlVar 0 (toInteger index) (toInteger (length ctx))
    Nothing -> error "Missing free variable"
termToNlTerm (Abstraction x body) ctx =
    NlAbs 0 x (termToNlTerm body ((x, NameBind) : ctx))
termToNlTerm (Application f t) ctx =
    NlApp 0 (termToNlTerm f ctx) (termToNlTerm t ctx)

freshName :: String -> Context -> (String, Context)
freshName x ctx = case lookupIndex x ctx of
    Just _ -> freshName (x ++ "'") ctx
    Nothing -> (x, (x, NameBind) : ctx)

-- Helper function to lookup the index of a variable in the context
lookupIndex :: String -> Context -> Maybe Int
lookupIndex x ctx = elemIndex x (map fst ctx)

getIndexElement :: [a] -> Int -> a
getIndexElement list index
    | index < 0 = error ":'("                   -- Index is negative
    | index < length list = (head (drop index list))  -- Index is within bounds
    | otherwise = error ":'("                  -- Index is out of bounds

---------------- Complete Evaluator
run :: Step -> Int -> String -> String
run step fuel source = case parseLambda source of
    Left err -> show err
    Right expr ->
        let ctx = [(x, NameBind) | x <- freeVars expr]
        in either id (termToString ctx) (eval step fuel (termToNlTerm expr ctx))

evaluator :: String -> String
evaluator = run eval' 10000

normalize :: Int -> String -> String
normalize = run normalStep
