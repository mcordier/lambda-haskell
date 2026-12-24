-- | Compile the parser's lambda terms to S, K and I by bracket abstraction.
module SKI (SKI(..), compile, step, pretty) where

import Parser (Term(..))

-- Application associates to the left. Free names are distinct from primitives.
infixl 9 :@
data SKI = S | K | I | Free String | SKI :@ SKI
    deriving (Eq, Show)

compile :: Term -> SKI
compile (Var x) = Free x
compile (Application f a) = compile f :@ compile a
compile (Abstraction x body) = abstract x (compile body)

-- [x]t applied to an argument substitutes it for every free x in t.
-- Inner binders have already been eliminated, so shadowing needs no fresh names.
abstract :: String -> SKI -> SKI
abstract x (Free y) | x == y = I
abstract x t@(f :@ a)
    | occurs x t = S :@ abstract x f :@ abstract x a
abstract _ t = K :@ t

occurs :: String -> SKI -> Bool
occurs x (Free y) = x == y
occurs x (f :@ a) = occurs x f || occurs x a
occurs _ _ = False

-- | One leftmost-outermost reduction. Nothing means normal form.
step :: SKI -> Maybe SKI
step (I :@ x) = Just x
step (K :@ x :@ _) = Just x
step (S :@ f :@ g :@ x) = Just (f :@ x :@ (g :@ x))
step (f :@ a) = case step f of
    Just f' -> Just (f' :@ a)
    Nothing -> (f :@) <$> step a
step _ = Nothing

-- | Parenthesize only right-nested applications. Quote names that would
-- otherwise look like combinators.
pretty :: SKI -> String
pretty term = render term ""
  where
    render :: SKI -> ShowS
    render S = showChar 'S'
    render K = showChar 'K'
    render I = showChar 'I'
    render (Free x)
        | x `elem` ["S", "K", "I"] = shows x
        | otherwise = showString x
    render (f :@ a) = render f . showChar ' ' . argument a

    argument t@(_ :@ _) = showParen True (render t)
    argument t = render t
