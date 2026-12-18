-- | Термы расширенного λ-исчисления и их свободные переменные.
module Syntax where

import Data.Set (Set)
import Data.Set qualified as Set

data BinOp = Plus | Minus | Mult | Eq
  deriving Eq

instance Show BinOp where
  show = \case -- то же самое, что \x -> case x of
    Plus -> "+"
    Minus -> "-"
    Mult -> "*"
    Eq -> "=="

type VarName = String

-- Термы нашего расширенного лямбда-исчисления.
data Expr
  = Const Int
  | BinOp BinOp Expr Expr
  | If Expr Expr Expr
  | Var VarName
  | App Expr Expr
  | Lam VarName Expr
  deriving Eq

instance Show Expr where
  show = \case
    Const n -> show n
    BinOp op l r -> inParens $ show l <> " " <> show op <> " " <> show r
    If c t e -> inParens $ "if " <> show c <> " then " <> show t <> " else " <> show e
    Var name -> name
    App f arg -> inParens $ show f <> " " <> show arg
    Lam name body -> inParens $ "\\" <> name <> ". " <> show body
    where
      inParens s = "(" <> s <> ")"

-- Введём вспомогательные функции для удобства конструирования выражений.

c :: Int -> Expr
c = Const

if_ :: Expr -> Expr -> Expr -> Expr
if_ = If

infixl 6 .+
infixl 6 .-
infixl 7 .*
infix 4 .==
(.+), (.-), (.*), (.==) :: Expr -> Expr -> Expr
(.+) = BinOp Plus
(.-) = BinOp Minus
(.*) = BinOp Mult
(.==) = BinOp Eq

v :: VarName -> Expr
v = Var

infixl 9 @@
(@@) :: Expr -> Expr -> Expr
(@@) = App

lam :: VarName -> Expr -> Expr
lam = Lam

-- Возвращает множество свободных переменных терма.
freeVars :: Expr -> Set VarName
freeVars = \case
  Const _ -> Set.empty
  BinOp _ lhs rhs -> freeVars lhs <> freeVars rhs
  If c t e -> freeVars c <> freeVars t <> freeVars e
  Var name -> Set.singleton name
  App lhs rhs -> freeVars lhs <> freeVars rhs
  Lam name body -> name `Set.delete` freeVars body
