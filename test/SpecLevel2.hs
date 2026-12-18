module SpecLevel2 where

import Data.Map qualified as Map
import Examples (fac)
import Syntax
import Types
import Level2
import Test.Inference
import Test.Prelude

tests :: NamedTests
tests = nameTests 2 [pairs, evaluation]

pairs :: Test
pairs = TestList
  [ pair (lam "x" $ v "g" @@ v "x") [("g", a :-> b)] (a :-> b)
  , pair (v "f" @@ lam "x" (v "g" @@ v "x") @@ v "x")
      [("f", (a :-> b) :-> r :-> TVar "out"), ("g", a :-> b), ("x", r)] (TVar "out")
  , pair (lam "x" $ lam "x" $ v "x") [] (a :-> b :-> b)
  , pair (v "x") [("x", a)] a
  , pair (if_ (v "b") (v "f" @@ (v "f" @@ c 1)) (c 0))
      [("b", TBool), ("f", TInt :-> TInt)] TInt
  , TestCase $ expectLeft (principalPair (v "x" @@ v "x"))
  ]
  where
    pair term bindings expected = TestCase $
      expectRight (principalPair term) $ \(Env actual, ty) -> do
        let env = Map.fromList bindings
        assertEqual "свободные имена" (Map.keys env) (Map.keys actual)
        assertTypes "главная пара" (map toOracle (expected : Map.elems env))
          (map toOracle (ty : Map.elems actual))

evaluation :: Test
evaluation = TestList
  [ value (fac @@ c 5) (Number 120)
  , value (fac @@ c 0) (Number 1)
  , value (lam "x" (v "x" .== c 2) @@ c 1) (Boolean False)
  , value (lam "x" (if_ (v "x" .== c 1) (c 7) (v "unknown")) @@ c 1) (Number 7)
  , value (lam "x" (lam "x" (v "x") @@ c 3) @@ c 1) (Number 3)
  , TestCase $ assertEqual "тело видит окружение определения, аргумент — окружение вызова"
      (Right (Number 42)) $
      eval (v "f" @@ v "x") (Map.fromList
        [("f", Closure "y" (Map.singleton "x" (Number 40)) (v "x" .+ v "y")), ("x", Number 2)])
  , TestCase $ expectLeft (eval (if_ (v "x") (c 4) (c 5)) (Map.singleton "x" (Number 3)))
  , TestCase $ expectLeft (eval (c 1 @@ c 2) Map.empty)
  , TestCase $ expectLeft (eval (lam "x" (c 1) @@ v "missing") Map.empty)
  ]
  where
    value term expected = TestCase $ assertEqual (show term) (Right expected) (eval term Map.empty)
