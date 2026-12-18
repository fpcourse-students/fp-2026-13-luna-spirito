-- | Примеры термов для запуска в GHCi.
module Examples where

import Syntax

-- Комбинатор рекурсии Z.
-- В отличие от комбинатора Y, работает в энергичных языках.
-- Ожидает функцию двух аргументов.
fix :: Expr
fix = lam "f" (step @@ step)
  where
    step = lam "x" (v "f" @@ lam "y" (v "x" @@ v "x" @@ v "y"))

-- Реализация факториала.
-- Распечатайте её в ghci.
fac :: Expr
fac = fix @@ lam "rec" (lam "n" $
  if_ (v "n" .== c 0)
    (c 1)
    (v "n" .* v "rec" @@ (v "n" .- c 1)))
