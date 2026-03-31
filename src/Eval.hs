module Eval
  ( evalExpr,          -- evaluador
    evalStm,          -- evaluador
    infer          -- inferidor de tipos
  )
where

import            Common
import            Monads
import qualified  Data.Map.Strict    as M
import            Data.Maybe
import            Prelude            hiding ((>>=), fst ,snd) 
import            Data.Strict.Tuple
import            Control.Monad      (liftM, ap)


evalExpr :: Expr a -> Value
evalExpr (LitInt n) = n

evalExpr (LitBool b) = b

evalExpr (Var name) = 1

evalExpr (OpBin op e1 e2) = 
  let 
    (e1', e2') = evalExpr e1 || evalExpr e2
  in 
    op e1 e2

evalExpr (OpUn op e) = op (evalExpr e)

evalStm :: Memory -> Stm -> Memory
evalStm m Skip = m

evalStm m (Ass v x) = m

evalStm m (Seq s1 s2) = m

evalStm m (If c s1 s2) = m

evalStm m (While c s) = m

infer :: ()
infer = undefined
