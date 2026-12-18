-- | Вывод типов для программ с let.
module Level3 where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Syntax
import Types
import Level1 (solve)
import MetaUtils (todo)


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

inferProg :: Env -> Prog -> Either String Ty
inferProg = todo "inferProg"
