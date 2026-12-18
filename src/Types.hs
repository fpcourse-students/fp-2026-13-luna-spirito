-- | Типы, контексты, подстановки и свежие переменные для вывода типов.
module Types where

import Control.Monad.State.Strict (StateT, evalStateT, get, put)
import Data.Map (Map, (!?))
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Syntax (VarName)

-- Имена типовых переменных и мета-переменных.
type TyName = String

-- Конструкторы данных - тоже функции, поэтому ничто не помешает нам
-- использовать вместо них операторы.
infixr 3 :->

-- Типы.
data Ty
  = TVar TyName
  | Ty :-> Ty
  | TInt
  | TBool
  deriving Eq

instance Show Ty where
  show = \case
    TVar name -> name
    arg :-> res -> "(" <> show arg <> " -> " <> show res <> ")"
    TInt -> "Int"
    TBool -> "Bool"

-- Контекст типизации.
newtype Env = Env { getEnv :: Map VarName Ty }
  deriving (Eq, Show)

envOf :: [(VarName, Ty)] -> Env
envOf = Env . Map.fromList

-- Типовая подстановка.
newtype SubstTy = SubstTy { getSubstTy :: Map TyName Ty }
  deriving (Eq, Show)

substTyOf :: [(TyName, Ty)] -> SubstTy
substTyOf = SubstTy . Map.fromList


-- Возвращает множество свободных переменных типа.
-- У нас все типовые переменные такие.
freeTVars :: Ty -> Set TyName
freeTVars = \case
  TVar name -> Set.singleton name
  lhs :-> rhs -> freeTVars lhs <> freeTVars rhs
  TInt -> Set.empty
  TBool -> Set.empty

-- Применение подстановки к типу.
appSubstTy :: SubstTy -> Ty -> Ty
appSubstTy subst = \case
  v@(TVar name) -> fromMaybe v (getSubstTy subst !? name)
  lhs :-> rhs -> subst `appSubstTy` lhs :-> subst `appSubstTy` rhs
  TInt -> TInt
  TBool -> TBool

-- Применение подстановки к контексту.
appSubstEnv :: SubstTy -> Env -> Env
appSubstEnv subst (Env env) = Env $ (subst `appSubstTy`) <$> env

-- new <> old сначала применяет old, затем new.
instance Semigroup SubstTy where
  SubstTy lhs <> SubstTy rhs = SubstTy $
    Map.map (SubstTy lhs `appSubstTy`) rhs <> lhs

instance Monoid SubstTy where
  mempty = SubstTy Map.empty


type Equation = (Ty, Ty)

-- Состояние — номер следующей типовой переменной.
type Infer a = StateT Integer (Either String) a

runInfer :: Infer a -> Either String a
runInfer action = evalStateT action 0

fresh :: Infer Ty
fresh = do
  n <- get
  put (n + 1)
  pure (TVar ("?" <> show n))
