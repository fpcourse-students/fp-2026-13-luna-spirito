-- | Тривиальная типовыводилка для термов по Чёрчу.
module Church where

import Control.Monad (guard)
import Data.Map (Map, (!?))
import Data.Map qualified as Map
import Text.PrettyPrint.GenericPretty

type Name = String

data Type
  = TVar Name
  | Type :-> Type
  deriving Eq

data ChTerm
  = Var Name
  | ChTerm :@ ChTerm
  | Lam Type Name ChTerm
  deriving Eq

lam :: Type -> String -> ChTerm -> ChTerm
lam = Lam

v :: String -> ChTerm
v = Var

t :: String -> Type
t = TVar

-- (\f x -> f x) (\x -> x)
example0 :: ChTerm
example0 = func :@ lam (t "a") "x" (v "x")
  where
    body = v "f" :@ v "x"
    func = lam (t "a" :-> t "a") "f" $ lam (t "a") "x" body

type Ctx = Map Name Type

infer :: Ctx -> ChTerm -> Maybe Type
infer ctx term = case term of
  Var name -> ctx !? name
  lhs :@ rhs -> do
    (tyArg :-> tyRes) <- infer ctx lhs
    tyArg' <- infer ctx rhs
    guard $ tyArg == tyArg'
    pure tyRes
  Lam ty name body -> do
    tyRes <- infer (Map.insert name ty ctx) body
    pure $ ty :-> tyRes

infer0 :: ChTerm -> Maybe Type
infer0 = infer Map.empty

deriving stock instance Generic Type
instance Out Type
instance Show Type where
  show = pretty
deriving stock instance Generic ChTerm
instance Out ChTerm
instance Show ChTerm where
  show = pretty
