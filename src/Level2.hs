-- | Задачи для уверенности.
module Level2 where

import Control.Monad.Except (throwError)
import Data.Map (Map)
import Data.Map qualified as Map
import Syntax
import Types
import Level1 (equations, solve)
import MetaUtils (todo)


-- 2.1. Главная пара открытого терма.
--
-- Для терма с неизвестными типами свободных имён найдите главную пару:
-- начальный контекст после применения решения и тип результата.
-- Например, для λx. g x ответ имеет вид (g : a → b ⊢ a → b).
-- Связанные имена в результирующий контекст не попадают.

principalPair :: Expr -> Either String (Env, Ty)
principalPair = todo "principalPair"


-- 2.2. Вычисление с замыканиями.
--
-- Допишите вычисление переменной, абстракции и аппликации.
-- Замыкание запоминает окружение в точке определения λ. Вызов вычисляет
-- аргумент в окружении вызова и выполняет тело в расширенном окружении замыкания.
-- При неизвестном имени или вызове нефункции сообщите об ошибке через throwError.
--
-- eval (fac @@ c 5) mempty ~> Right (Number 120)

data Value
  = Number Int
  | Boolean Bool
  | Closure VarName (Map VarName Value) Expr
  deriving (Eq, Show)

asNumber :: Value -> Either String Int
asNumber = \case
  Number n -> Right n
  other -> throwError ("Ожидалось число, получено " <> show other)

evalBinOp :: BinOp -> Int -> Int -> Value
evalBinOp op x y = case op of
  Plus -> Number (x + y)
  Minus -> Number (x - y)
  Mult -> Number (x * y)
  Eq -> Boolean (x == y)

eval :: Expr -> Map VarName Value -> Either String Value
eval term env = case term of
  Const n -> Right (Number n)
  BinOp op l r -> do
    x <- eval l env >>= asNumber
    y <- eval r env >>= asNumber
    pure (evalBinOp op x y)
  If cond yes no -> eval cond env >>= \case
    Boolean flag -> eval (if flag then yes else no) env
    other -> throwError ("Ожидалось условие типа Bool, получено " <> show other)
  Var _ -> todo "eval.Var"
  Lam _ _ -> todo "eval.Lam"
  App _ _ -> todo "eval.App"
