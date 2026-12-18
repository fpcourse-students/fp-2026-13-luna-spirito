module SpecLevel3 where

import Syntax
import Types
import Level3
import Test.Inference
import Test.Prelude

tests :: NamedTests
tests = nameTests 3 [polymorphism]

polymorphism :: Test
polymorphism = TestList
  [ closed (LetIn "id" ident (Expr (useTwice (v "id")))) TInt
  , TestCase $ expectRight (inferProg (envOf [("x", a)])
      (LetIn "k" (lam "y" (v "x")) (Expr (if_ (v "k" @@ c 1) (v "k" @@ (c 1 .== c 1)) (c 2 .== c 3))))) $
      assertEqual "обобщается аргумент k, результат связан с x" TBool
  , TestCase $ expectLeft (inferProg (envOf [("x", a)])
      (LetIn "k" (lam "y" (v "x")) (Expr (if_ (v "k" @@ c 1) (v "k" @@ c 2) (c 3)))))
  , TestCase $ expectLeft (inferProg empty
      (LetIn "id" ident (Expr (lam "id" (useTwice (v "id"))))))
  , closed prog TInt
  , closed (LetIn "id" ident (LetIn "f" (v "id") (Expr (useTwice (v "f"))))) TInt
  , closed (LetIn "id" ident (Expr (v "id" @@ v "id"))) (a :-> a)
  , closed (LetIn "x" (c 1) (LetIn "x" (v "x" .== c 2) (Expr (v "x")))) TBool
  , TestCase $ expectLeft (inferProg empty (Expr (lam "id" (useTwice (v "id")) @@ ident)))
  , TestCase $ expectLeft (inferProg (envOf [("x", a)]) (LetIn "y" (v "x") (Expr (useTwice (v "y")))))
  , TestCase $ expectLeft (inferProg (envOf [("x", a)])
      (LetIn "y" (v "x" .+ c 1) (Expr (if_ (v "x") (c 1) (c 0)))))
  , TestCase $ expectLeft (inferProg empty (LetIn "x" (v "x") (Expr (c 1))))
  , TestCase $ expectRight (inferProg (envOf [("x", TVar "t0")]) (Expr (lam "y" $ v "x"))) $
      \ty -> assertTypes "свежесть относительно входного контекста"
        [toOracle (a :-> b)] [toOracle ty]
  ]
  where
    ident = lam "x" (v "x")
    empty = envOf []
    useTwice f = if_ (f @@ (c 1 .== c 1)) (f @@ c 1) (c 0)
    closed program expected = TestCase $
      expectRight (inferProg empty program) $ \ty ->
        assertTypes "тип программы" [toOracle expected] [toOracle ty]
