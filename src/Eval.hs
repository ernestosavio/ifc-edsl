{-# LANGUAGE StandaloneDeriving, FlexibleContexts, GeneralizedNewtypeDeriving, FlexibleInstances, MultiParamTypeClasses, UndecidableInstances #-}
-- {-# LANGUAGE FlexibleInstances     #-}
-- {-# LANGUAGE MultiParamTypeClasses #-}
-- {-# LANGUAGE UndecidableInstances  #-}

module Eval
  ( eval,          -- evaluador
    stepStm,          -- evaluador
    infer            -- inferidor de tipos
  )
where

import            Common
import            Monads
import qualified  Data.Map.Strict    as M
import            Data.Maybe
import            Prelude            hiding ((>>=), fst ,snd) 
import            Data.Strict.Tuple
import            Control.Monad.State    
import            Control.Monad.Except
import            Control.Monad      (liftM, ap)


-- Entorno inicial
initMemory :: Env
initMemory = M.empty

-- Monada de mis evaluadores
type MemoryMonad a = StateT Env (Either Error) a

-- Monada mtl-style (puedo usar las funciones propias de cada monada
-- sin utilizar lift)
newtype Memory a = Result { runResult :: MemoryMonad a }
  deriving (Functor, Applicative, Monad, MonadState Env, MonadError Error)


eval :: Expr a -> a
eval p = case (evalStateT (runResult (evalExpr p)) initMemory) of
           (Left e)    -> error (show e)
           (Right res) -> res 

evalExpr :: Expr a -> Memory a
evalExpr (LitInt n) = return n

evalExpr LitBTrue = return True

evalExpr LitBFalse = return False

evalExpr (Var name) = 
  do  {
        env <- get;
        case (M.lookup name env) of
          Nothing -> throwError("Variable" ++ name ++ "not exists")
          (Just n) -> return n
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
        return (x - y)
      }

evalExpr (Times e1 e2) = 
  do  {
        x <- evalExpr e1;
        y <- evalExpr e2;
        return (x * y)
      }

evalExpr (Div e1 e2) = 
  do  {
        y <- evalExpr e2;
        case y of
          0 ->  throwError("Can not divide by zero")
          n ->  do  {
                      x <- evalExpr e1;
                      return (x `div` y)
                    }
      }

evalExpr (Lt e1 e2) = 
  do  {
        a <- evalExpr e1;
        b <- evalExpr e2;
        return (a < b)
      }

evalExpr (Gt e1 e2) = 
  do  {
        a <- evalExpr e1;
        b <- evalExpr e2;
        return (a > b)
      }

evalExpr (Eq e1 e2) = 
  do  {
        a <- evalExpr e1;
        b <- evalExpr e2;
        return (a == b)
      }

evalExpr (And e1 e2) = 
  do  {
        a <- evalExpr e1;
        b <- evalExpr e2;
        return (a && b)
      }

evalExpr (Or e1 e2) = 
  do  {
        a <- evalExpr e1;
        b <- evalExpr e2;
        return (a || b)
      }

evalExpr (Not e) = 
  do  {
        a <- evalExpr e;
        return (not a)
      }

stepStm :: Stm -> Memory Stm
stepStm Skip = return Skip

stepStm (Ass var e) = 
  do  {
        x <- evalExpr e;
        env <- get;
        put (M.insert var x env);

        return Skip
      }

stepStm (Seq Skip stm2) = return stm2 
stepStm (Seq stm1 stm2) = 
  do  {
        s1 <- stepStm stm1;
        
        return (Seq s1 stm2)
      }

stepStm (If e stm1 stm2) = 
  do  {
        b <- evalExpr e;
        if b then return stm1 else return stm2
      }

stepStm w@(While e stm) = 
  do  {
        b <- evalExpr e;
        if b then return (Seq stm w) else return Skip
      }

-- TODO
infer :: () 
infer = undefined
