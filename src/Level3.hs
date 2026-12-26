-- | Вывод типов для программ с let.
module Level3 where

import Data.Map (Map, keysSet, fromSet, foldlWithKey)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Syntax
import Types
import Level1 (solve)
import MetaUtils (todo)
import Data.Traversable (for)
import Control.Monad.Error.Class (MonadError(..))


-- 3.1. Полиморфный let.
--
-- Выведите тип программы с нерекурсивным let при заданных типах
-- свободных имён. Например:
--   let id = λx. x in if (id (1 == 1)) then id 1 else 0 : Int
-- Правая часть имеет тип a → a. В пустом окружении a можно обобщить:
-- id получает схему ∀a. a → a. В условии нужен экземпляр Bool → Bool,
-- в первой ветви — Int → Int.
--
-- Для каждого чтения имени заменяйте связанные переменные схемы свежими,
-- одинаково во всех вхождениях внутри одного экземпляра.
--
-- Для let сначала решите ограничения правой части и примените подстановку
-- к типу и окружению. Обобщите переменные типа, свободные в нём и отсутствующие
-- среди свободных переменных обновлённого окружения. Например, при x : a
-- схема для let y = x не содержит кванторов. Типы λ-параметров мономорфны.
--
-- Имена вида ?0, ?1, … отведены генератору. Во входном контексте
-- используются другие имена, например a и b. Запускайте runInfer один раз
-- на всю программу.

-- Forall {a,b} (a → b) связывает a и b. Монотип имеет пустое множество кванторов.
data Scheme = Forall (Set TyName) Ty
  deriving (Eq, Show)

type Schemes = Map VarName Scheme

data Prog
  = Expr Expr
  | LetIn VarName Expr Prog
  deriving (Eq, Show)

-- С помощью compose строим две функции: f :: Int → Int и g :: Int → Bool.
prog :: Prog
prog =
  LetIn "compose" (lam "f" $ lam "g" $ lam "x" $ v "f" @@ (v "g" @@ v "x")) $
  LetIn "id" (lam "x" (v "x")) $
  LetIn "incr" (lam "x" $ v "x" .+ c 1) $
  LetIn "isZero" (lam "x" $ v "x" .== c 0) $
  LetIn "f" (v "compose" @@ v "incr" @@ v "incr") $
  LetIn "g" (v "compose" @@ v "isZero" @@ v "id") $
  Expr $ if_ (v "g" @@ (v "f" @@ c 0)) (c 1) (c 0)

instantiate :: Scheme -> Infer Ty
instantiate (Forall args b) = do
  let argsMap = Map.fromSet (const ()) args
  bound <- for argsMap $ const fresh
  pure $ appSubstTy (SubstTy bound) b

equations :: Schemes -> Expr -> Ty -> Infer [Equation]
equations env term expected = case term of
  Const _ -> pure [(expected, TInt)]
  BinOp op l r -> do
    left <- equations env l TInt
    right <- equations env r TInt
    let result = if op == Eq then TBool else TInt
    pure ((expected, result) : left ++ right)
  Var name -> case Map.lookup name env of
    Nothing -> throwError ("Свободная переменная: " <> name)
    Just ty -> do
      ty' <- instantiate ty
      pure [(expected, ty')]
  Lam n body -> do
    aTy <- fresh
    bTy <- fresh
    bodyEqs <- equations (Map.insert n (Forall mempty aTy) env) body bTy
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

appSubstScheme :: SubstTy -> Scheme -> Scheme
appSubstScheme subst (Forall x a) =
  Forall x (appSubstTy (SubstTy $ Map.withoutKeys (getSubstTy subst) x) a)

poly :: Schemes -> Expr -> Infer (Schemes, Ty)
poly schemes b = do
  bT <- fresh
  eqs <- equations schemes b bT
  subst <- solve eqs
  pure (appSubstScheme subst <$> schemes, appSubstTy subst bT)

progEquations :: Schemes -> Prog -> Infer Ty
progEquations schemes = \case
  LetIn a b c -> do
    (schemes', bT) <- poly schemes b
    let schemeFreeVars (Forall x body) = freeTVars body `Set.difference` x
    let free = foldl' (\acc scheme -> acc `Set.difference` schemeFreeVars scheme) (freeTVars bT) schemes'
    progEquations (Map.insert a (Forall free bT) schemes') c
  Expr e -> snd <$> poly schemes e

inferProg :: Env -> Prog -> Either String Ty
inferProg (Env env) = runInfer . progEquations (Forall mempty <$> env)
