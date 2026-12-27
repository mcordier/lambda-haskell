module Main (main) where

import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Evaluator (evaluator, normalize)
import Parser (parseLambda)
import SKI (SKI(..), compile, pretty, step)

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check label expected actual = unless (actual == expected) $
    fail (label ++ " expected " ++ show expected ++ ", got " ++ show actual)

compiled :: String -> IO SKI
compiled source = either (fail . show) (pure . compile) (parseLambda source)

-- Bound test reductions so a bug cannot make the test suite loop forever.
normal :: Int -> SKI -> IO SKI
normal fuel t = case step t of
    Nothing -> pure t
    Just t' | fuel > 0 -> normal (fuel - 1) t'
            | otherwise -> fail "SKI reduction exceeded the step limit"

closed :: SKI -> Bool
closed (Free _) = False
closed (f :@ a) = closed f && closed a
closed _ = True

main :: IO ()
main = do
    let a = Free "a"
        b = Free "b"
        f = Free "f"
    forM_ [ ("LAMBDA x. x", I)
          , ("LAMBDA x. y", K :@ Free "y")
          , ("LAMBDA x. a b", K :@ (a :@ b))
          , ("LAMBDA x. x x", S :@ I :@ I)
          , ("LAMBDA x. f x", S :@ (K :@ f) :@ I)
          , ("LAMBDA x. LAMBDA x. x", K :@ I)
          , ("(LAMBDA x. x) a", I :@ a)
          ] $ \(source, expected) ->
        compiled source >>= check source expected

    check "constant discards its argument" (Just a) (step (K :@ a :@ (I :@ b)))
    check "partial application" Nothing (step (S :@ I :@ I))
    check "S rule" (Just (f :@ a :@ (I :@ a))) (step (S :@ f :@ I :@ a))
    check "leftmost redex" (Just (a :@ (I :@ b))) (step (I :@ a :@ (I :@ b)))
    check "right subterm" (Just (a :@ b)) (step (a :@ (I :@ b)))
    check "grouping" "S (K f) I" (pretty (S :@ (K :@ f) :@ I))
    check "free I" "\"I\"" (pretty (Free "I"))

    forM_ [ ("((LAMBDA x. LAMBDA y. x) a) b", a)
          , ("((LAMBDA x. LAMBDA x. x) a) b", b)
          , ("((LAMBDA x. LAMBDA y. x y) y) b", Free "y" :@ b)
          , ("(@true a) b", a)
          , ("(@false a) b", b)
          , ("(2 f) a", f :@ (f :@ a))
          ] $ \(source, expected) ->
        compiled source >>= normal 100 >>= check source expected

    forM_ ["succ", "pred", "plus", "sub", "true", "false", "and", "or", "not"] $
        \name -> compiled ("@" ++ name) >>= check name True . closed
    forM_ ["LAMBDA x.", "a?", "(a", "@unknown"] $ \bad ->
        check bad True (isLeft (parseLambda bad))
    check "interpreter still evaluates identity" "(LAMBDA t. (LAMBDA f. t))"
        (evaluator "(LAMBDA x. x) @true")
    checkInterpreter
    putStrLn "SKI and interpreter checks passed."

checkInterpreter :: IO ()
checkInterpreter = do
    let assertCase label ok = unless ok (fail label)
        nf = normalize 500
        omega = "(LAMBDA x. x x) (LAMBDA x. x x)"
    mapM_ (\s -> assertCase s (isLeft (parseLambda s))) ["@bad","x?","(x","LAMBDA x."]
    assertCase "left association" (nf "a b c" == "a b c")
    assertCase "scope" (nf "(LAMBDA x. x) x" == "x")
    assertCase "capture" (nf "(LAMBDA x. LAMBDA y. x) y" == "(LAMBDA y'. y)")
    assertCase "shadowing" (nf "LAMBDA x. LAMBDA x. x" == "(LAMBDA x. (LAMBDA x'. x'))")
    assertCase "CBV" (evaluator "@or @false @true" == evaluator "@true")
    assertCase "weak" (evaluator "LAMBDA x. (LAMBDA y. y) x" /= nf "LAMBDA x. x")
    assertCase "self-loop" (evaluator omega == "Step limit reached")
    assertCase "limit" (normalize 0 "a" == "a" && normalize 2 omega == "Step limit reached")
    assertCase "order" (nf ("(LAMBDA y. a) (" ++ omega ++ ")") == "a")
    assertCase "read back" (nf (evaluator "@plus 1 1") == nf "2")
    mapM_ (\(s,n) -> assertCase s (nf (s ++ " a b") == nf (n ++ " a b")))
        [("@plus 1 2","3"),("@sub 3 1","2"),("@sub 1 2","0"),("@pred 0","0"),("@succ 2","3")]
