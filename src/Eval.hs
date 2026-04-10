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
import            Control.Monad.State    
import            Control.Monad      (liftM, ap)


-- Estado que llevara la monada
type State = Pair Env PC

-- Entorno inicial
initMemory :: Env
initMemory = M.empty

-- Resultado (valores) de mi evaluacion monadica de expresiones
type Value a = 
  (MonadState Env m, MonadError Error m) => StateT Env (Either Error) a

-- Resultado de mi evaluacion monadica de sentencias
-- type Memory a = ... TODO

evalExpr :: Expr a -> Value a
evalExpr (LitInt n) = return n

evalExpr (LitBool b) = return b

evalExpr (Var name) = 
  do  {
        env <- get();
        case M.lookup(env) of
          Nothing -> throwError("Variable" ++ name ++ "not exists")
          Just n -> return n
      }

evalExpr (UMinus e) = 
  do  {
        x <- evalExpr e;
        return x 
      }

evalExpr (Minus e1 e2) = 
  do  {
        x <- evalExpr e1;
        y <- evalExpr e2;
        return x - y
      }

evalExpr (Times x y) = 
  do  {
        x <- evalExpr e1;
        y <- evalExpr e2;
        return x * y
      }

evalExpr (Div x y) = 
  do  {
        y <- evalExpr e2;
        case y of
          0 ->  throwError("Can not divide by zero")
          n ->  do  {
                      x <- evalExpr e1;
                      return x `div` y
                    }
      }

evalExpr (Lt e1 e2) = 
  do  {
        a <- evalExpr e1;
        b <- evalExpr e2;
        return a < b
      }

evalExpr (Gt e1 e2) = 
  do  {
        a <- evalExpr e1;
        b <- evalExpr e2;
        return a > b
      }

evalExpr (Eq e1 e2) = 
  do  {
        a <- evalExpr e1;
        b <- evalExpr e2;
        return a == b
      }

evalExpr (And e1 e2) = 
  do  {
        a <- evalExpr e1;
        b <- evalExpr e2;
        return a && b
      }

evalExpr (Or e1 e2) = 
  do  {
        a <- evalExpr e1;
        b <- evalExpr e2;
        return a || b
      }

evalExpr (Not a) = 
  do  {
        a <- evalExpr e1;
        return (not a)
      }

evalStm :: Memory -> Stm -> Memory
evalStm m Skip = m

evalStm m (Ass v x) = m

evalStm m (Seq s1 s2) = m

evalStm m (If c s1 s2) = m

evalStm m (While c s) = m

-- TODO
infer :: () 
infer = undefined
