-- | Вывод типов для замкнутых термов по Карри.
module Level1 where

import Control.Monad.Except (MonadError, throwError)
import Data.Bifunctor (bimap)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Syntax
import Types
import MetaUtils (todo)
import Control.Monad (when, foldM)
import Data.Functor (($>))


-- 1.1. Построение ограничений.
--
-- Допишите ветви Lam, App и If в equations. Последний аргумент —
-- ожидаемый тип терма.

equations :: Env -> Expr -> Ty -> Infer [Equation]
equations env@(Env types) term expected = case term of
  Const _ -> pure [(expected, TInt)]
  BinOp op l r -> do
    left <- equations env l TInt
    right <- equations env r TInt
    let result = if op == Eq then TBool else TInt
    pure ((expected, result) : left ++ right)
  Var name -> case Map.lookup name types of
    Nothing -> throwError ("Свободная переменная: " <> name)
    Just ty -> pure [(expected, ty)]
  Lam n body -> do
    aTy <- fresh
    bTy <- fresh
    bodyEqs <- equations (Env $ Map.insert n aTy types) body bTy
    pure $ (expected, aTy :-> bTy):bodyEqs
  App f a -> do
    aTy <- fresh
    bTy <- fresh
    l <- equations env f (aTy :-> bTy)
    r <- equations env a aTy
    pure $ (expected, bTy):(l++r)
  If cond a b -> do
    cE <- equations env cond TBool
    aTy <- fresh
    cA <- equations env a aTy
    cB <- equations env b aTy
    pure $ (expected, aTy):(cE++cA++cB)

-- 1.2. Главный унификатор.
--
-- Найдите наиболее общий унификатор двух типов. Если его нет,
-- сообщите причину отказа.

inTy :: TyName -> Ty -> Bool
inTy x = go where
  go = \case
    TVar y -> x == y
    a :-> b -> go a || go b
    TInt -> False
    TBool -> False

unify :: forall m. MonadError String m => Ty -> Ty -> m SubstTy
unify aTy bTy = case (aTy, bTy) of
  (TVar a, TVar b)
    | a == b -> pure mempty
    | a < b -> pure $ substTyOf [(b, TVar a)]
    | a > b -> pure $ substTyOf [(a, TVar b)]
  (TVar a, b) -> do
    ensureNotIn a b
    pure $ substTyOf [(a, b)]
  (a, TVar b) -> do
    ensureNotIn b a
    pure $ substTyOf [(b, a)]
  (al :-> ar, bl :-> br) -> do
    u2 <- unify ar br
    u1 <- unify (appSubstTy u2 al) (appSubstTy u2 bl)
    pure $ u1 <> u2
  (al :-> ar, b) -> unify b (al :-> ar)
  (TInt, TInt) -> pure mempty
  (TInt, b) -> err TInt b
  (TBool, TBool) -> pure mempty
  (TBool, b) -> err TBool b
  where
    err :: (Show a, Show b) => a -> b -> m c
    err a b = throwError $ "Unable to unify " ++ show a ++ " with " ++ show b

    ensureNotIn a b =
      when (inTy a b) $ err a b


-- 1.3. Решение системы уравнений.
--
-- Решите систему, выбирая по одному уравнению и накапливая подстановку.
-- В системе [a ~ b → b, b ~ Int] итоговая подстановка переводит a в Int → Int.
-- В Types даны применение и композиция подстановок.

solve :: MonadError String m => [Equation] -> m SubstTy
solve = foldM
  (\s (a, b) -> do
    u <- unify (appSubstTy s a) (appSubstTy s b)
    pure $ u <> s)
  mempty

-- 1.4. Главный тип замкнутого терма.
--
-- Найдите главный тип замкнутого терма, применив решение системы ограничений
-- к типу корня. Если у терма нет типа, верните ошибку.

inferClosed :: Expr -> Either String Ty
inferClosed term = runInfer do
  outT <- fresh
  eqs <- equations (envOf []) term outT
  subst <- solve eqs
  pure $ appSubstTy subst outT
