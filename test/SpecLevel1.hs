module SpecLevel1 where

import Data.Set qualified as Set
import Syntax
import Types
import Level1
import Test.Inference
import Test.Prelude

tests :: NamedTests
tests = nameTests 1 [generation, unification, systems, closedTerms]

generation :: Test
generation = TestList
  [ check "тип связанной переменной" [] (lam "x" (v "x")) [a :-> a]
  , check "затенение внешнего x" [("x", TBool)] (lam "x" (v "x")) [TBool, a :-> a]
  , check "f x" [("f", a), ("x", b)] (v "f" @@ v "x") [b :-> r, b, r]
  , check "разные типы у двух вызовов" [("f", a), ("g", b)]
      (v "f" @@ (v "g" @@ c 1)) [TVar "p" :-> r, TInt :-> TVar "p", r]
  , check "ветви и условие" [("flag", a), ("x", b)]
      (if_ (v "flag") (v "x") (c 0)) [TBool, TInt, TInt]
  , check "полиморфный результат ветвления" [("x", a), ("y", b)]
      (if_ (c 0 .== c 1) (v "x") (v "y")) [r, r, r]
  , rejects "несовместимые ветви" (if_ (c 0 .== c 1) (c 2 .== c 3) (c 4))
  , rejects "число в условии" (if_ (c 3) (c 4) (c 5))
  , rejects "самоприменение" (lam "x" (v "x" @@ v "x"))
  , TestCase $ expectLeft $ runInfer (equations (envOf []) (v "f" @@ c 1) r)
  ]
  where
    check label bindings term expected = TestCase $
      let watched = map snd bindings ++ [r]
          action = equations (envOf bindings) term r
      in expectRight (runInfer action) $ \eqs ->
        expectRight (oracleImages eqs watched) (assertTypes label (map toOracle expected))
    rejects label term = TestCase $
      expectRight (runInfer (equations (envOf []) term r)) $ \eqs ->
        case oracleImages eqs [r] of
          Left _ -> pure ()
          Right result -> assertFailure (label ++ ": ожидалось противоречие, получили " ++ show result)

unification :: Test
unification = TestList $
  [ mostGeneral x y | (x, y) <-
      [(a, b), (a, a), (a :-> a, TInt :-> b), (a :-> b, b :-> a),
       (a :-> b, r), (TBool, b), (TInt, TInt), (TBool, TBool)]
  ] ++
  [ TestCase $ expectLeft (unify x y) | (x, y) <-
      [(a, a :-> b), (b :-> a, a), (TInt, TBool), (a :-> a, TInt :-> TBool)]
  ]
  where
    mostGeneral x y = TestCase $
      let watched = map TVar (Set.toList (freeTVars x <> freeTVars y))
      in expectRight (oracleImages [(x, y)] watched) $ \expected ->
        expectRight (unify x y) $ \s -> do
          assertEqual "стороны после подстановки" (appSubstTy s x) (appSubstTy s y)
          assertTypes "общность" expected (map (toOracle . appSubstTy s) watched)

systems :: Test
systems = TestList
  [ TestCase $ expectRight (solve []) (assertEqual "пустая система" mempty)
  , success [(a, b :-> b), (b, TInt)]
  , success [(b, TInt), (a, b :-> b)]
  , success [(a, b), (b, r)]
  , TestCase $ expectLeft (solve [(a, b), (a, b :-> r)])
  , TestCase $ expectLeft (solve [(a, TInt), (b, TBool), (a, b)])
  ]
  where
    success eqs = TestCase $
      let watched = [a, b, r]
      in expectRight (oracleImages eqs watched) $ \expected ->
        expectRight (solve eqs) $ \s ->
          assertTypes "итоговая подстановка" expected (map (toOracle . appSubstTy s) watched)

closedTerms :: Test
closedTerms = TestList
  [ TestCase $ expectRight (inferClosed (lam "x" (v "x"))) $
      \ty -> assertTypes "главный тип тождественной функции" [toOracle (a :-> a)] [toOracle ty]
  , TestCase $ assertEqual "оба вызова одной функции"
      (Right ((TInt :-> TInt) :-> TInt)) (inferClosed (lam "f" (v "f" @@ (v "f" @@ c 1))))
  , TestCase $ expectLeft (inferClosed (lam "f" (v "f" @@ v "f")))
  , TestCase $ expectLeft (inferClosed (lam "x" (v "free")))
  ]
