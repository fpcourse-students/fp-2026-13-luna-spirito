module Test.Inference where

import Control.Monad (foldM)
import Types
import Lambda.Syntax qualified as L
import Lambda.Types qualified as Oracle
import Test.Prelude

a, b, r :: Ty
a = TVar "a"
b = TVar "b"
r = TVar "r"

toOracle :: Ty -> L.Type
toOracle = \case
  TInt -> L.TCon "Int"
  TBool -> L.TCon "Bool"
  TVar x -> L.TVar x
  x :-> y -> L.TArr (toOracle x) (toOracle y)

-- Одна биекция для всех наблюдаемых типов (включая типы в контексте).
assertTypes :: String -> [L.Type] -> [L.Type] -> IO ()
assertTypes label expected actual =
  assertBool (label ++ ": ожидалось " ++ show expected ++ ", получено " ++ show actual) $
    length expected == length actual &&
      Oracle.typesEqualUpToRenaming (pack expected) (pack actual)
  where
    pack = foldr L.TArr (L.TCon "#")

expectRight :: Show e => Either e v -> (v -> IO ()) -> IO ()
expectRight result check = case result of
  Left err -> assertFailure ("Неожиданный отказ: " ++ show err)
  Right value -> check value

expectLeft :: Show v => Either String v -> IO ()
expectLeft = \case
  Left err -> assertBool "Укажите причину отказа" (not (null err))
  Right value -> assertFailure ("Ожидался отказ, получено " ++ show value)

-- Решатель из λ-проверялки позволяет проверять 1.1 отдельно от 1.2 и 1.3.
oracleImages :: [Equation] -> [Ty] -> Either Oracle.TypeError [L.Type]
oracleImages eqs watched = do
  subst <- foldM step [] eqs
  pure (map (Oracle.applySubst subst . toOracle) watched)
  where
    step subst (x, y) = Oracle.unify subst (toOracle x) (toOracle y)
