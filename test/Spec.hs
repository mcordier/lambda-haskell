module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import Evaluator (evaluator, normalize)
import Parser (parseLambda)

main :: IO ()
main = do
    let check label ok = unless ok (fail label)
        nf = normalize 500
        omega = "(LAMBDA x. x x) (LAMBDA x. x x)"
    mapM_ (\s -> check s (isLeft (parseLambda s))) ["@bad","x?","(x","LAMBDA x."]
    check "left association" (nf "a b c" == "a b c")
    check "scope" (nf "(LAMBDA x. x) x" == "x")
    check "capture" (nf "(LAMBDA x. LAMBDA y. x) y" == "(LAMBDA y'. y)")
    check "shadowing" (nf "LAMBDA x. LAMBDA x. x" == "(LAMBDA x. (LAMBDA x'. x'))")
    check "CBV" (evaluator "@or @false @true" == evaluator "@true")
    check "weak" (evaluator "LAMBDA x. (LAMBDA y. y) x" /= nf "LAMBDA x. x")
    check "self-loop" (evaluator omega == "Step limit reached")
    check "limit" (normalize 0 "a" == "a" && normalize 2 omega == "Step limit reached")
    check "order" (nf ("(LAMBDA y. a) (" ++ omega ++ ")") == "a")
    check "read back" (nf (evaluator "@plus 1 1") == nf "2")
    mapM_ (\(s,n) -> check s (nf (s ++ " a b") == nf (n ++ " a b")))
        [("@plus 1 2","3"),("@sub 3 1","2"),("@sub 1 2","0"),("@pred 0","0"),("@succ 2","3")]
