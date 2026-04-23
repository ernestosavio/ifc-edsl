{-# LANGUAGE StandaloneDeriving, FlexibleContexts, GeneralizedNewtypeDeriving, FlexibleInstances, MultiParamTypeClasses, UndecidableInstances #-}
-- {-# LANGUAGE FlexibleInstances     #-} -- TODO: Quitar ?
-- {-# LANGUAGE MultiParamTypeClasses #-} -- TODO: Quitar ?
-- {-# LANGUAGE UndecidableInstances  #-} -- TODO: Quitar ?

module Eval
  ( eval,          -- evaluador
    stepStm,          -- evaluador
    infer            -- inferidor de tipos
  )
where

import            Common
import            Monads
import qualified  Data.Map.Strict    as M
import            Data.Maybe -- TODO: Quitar ?
import            Prelude            hiding ((>>=), fst ,snd) 
import            Data.Strict.Tuple
import            Control.Monad.State    
import            Control.Monad.Except
import            Control.Monad.Writer
import            Control.Monad      (liftM, ap) -- TODO: Quitar ?


-- Entorno inicial
initMemory :: Env
initMemory = M.empty

-- Monada de mis evaluadores
type MemoryMonad a = StateT Env (Either Error) a

-- Monada mtl-style. Puedo usar las funciones propias de cada (clase de)
-- monada sin utilizar lift.
newtype Memory a = Memory { runMemory :: MemoryMonad a }
  deriving (Functor, Applicative, Monad, MonadState Env, MonadError Error)


-- eval :: Expr a -> a
-- eval p = case (evalStateT (runResult (evalExpr p)) initMemory) of
--            (Left e)    -> error (show e)
--            (Right res) -> res 

eval :: Stm -> Env
eval p = case (execStateT (runMemory (stepStmStar p)) initMemory) of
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

stepStmStar :: Stm -> Memory ()
stepStmStar Skip = return ()
stepStmStar stm  = 
  do  {
        s <- stepStm stm;
        stepStmStar s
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

-- Lattice Join an Meet of security lattice L (two levels)
lJoin :: L -> L -> L
lJoin _ High = High
lJoin High _ = High
lJoin x x    = x

lMeet :: L -> L -> L
lMeet _ Low = Low
lMeet Low _ = Low
lMeet x x    = x



-- Monada de mi inferidor
-- TODO: TypedEnv no deberia ser parte de una Reader en vez de 
-- una State ?
type TypedMemoryMonad a =
  WriterT Trace (StateT (Pair TypedEnv PC) (Either Error)) a

-- Monada mtl-style. Puedo usar las funciones propias de cada (clase de)
-- monada sin utilizar lift.
newtype TypedMemory a = TypedMemory { runTypedMemory :: TypedMemoryMonad a }
  deriving (Functor, Applicative, Monad, MonadState (Pair TypedEnv PC), MonadError Error, MonadWriter Trace)

-- inferidor de Expresiones

-- Inferidor binarios de expresiones
inferBinaryOp :: Expr a -> Expr a -> TypedMemory L
inferBinaryOp e1 e2 =
  do  {
        l1 <- inferExpr e1;
        l2 <- inferExpr e2;

        return (lJoin l1 l2)
      }

inferExpr :: Expr a -> TypedMemory L
inferExpr LitInt = return Low
inferExpr LitBTrue = return Low
inferExpr LitBFalse = return Low

inferExpr (Var name) =
  do  {
        env <- get;
        case (M.lookup name env) of
          Nothing -> throwError("Variable" ++ name ++ "not exists")
          (Just l) -> return l
      }

inferExpr (UMinus e) = inferExpr e
inferExpr (Plus e1 e2) = inferBinaryOp e1 e2
inferExpr (Minus e1 e2) = inferBinaryOp e1 e2
inferExpr (Times e1 e2) = inferBinaryOp e1 e2
inferExpr (Div e1 e2) = inferBinaryOp e1 e2

inferExpr (Lt e1 e2) = inferBinaryOp e1 e2
inferExpr (Gt e1 e2) = inferBinaryOp e1 e2
inferExpr (And e1 e2) = inferBinaryOp e1 e2
inferExpr (Or e1 e2) = inferBinaryOp e1 e2
inferExpr (Not e ) = inferExpr e
inferExpr (Eq e1 e2) = inferBinaryOp e1 e2

-- inferidor de Statements
infer :: Stm -> TypedMemory ()
infer Skip = return ()

infer (Ass name e) =
  do  {
        lVar <- inferExpr (Var name)

        case lVar of
          Low -> 
            do  {
                  lExp <- infer e;
                  case lExp of
                    Low -> 
                      do  {
                            (env :!: _) <- get;
                            put (env :!: Low);

                            return ()
                          }
                    High -> 
                      do  {
                            throwError("ASS - Expression" ++ e ++
                                        "has HIGH" ++
                                        "but Variable" ++ name ++
                                        "has LOW")
                          }
                    
                }

          High -> return ()
      }

-- infer (Seq stm1 stm2) =
--   do  {
--         (_ :!: pc1) <- get;
--         infer stm1;
--         (_ :!: pc2) <- get;
--         if (pc1 != pc2) 
--           then 
--             do  {
--                   throwError("SEQ - Stm1 has PC" ++ pc1 ++ 
--                           "but Stm2 has PC" ++ pc2)
--                 }
--           else 
--             do  {
--                   infer stm2;
--                   (_ :!: resultPC) <- get;

--                   if (pc1 != resultPC) 
--                     then 
--                       do  {
--                             throwError("SEQ - Stm1 and Stm2 has PC"
--                                         ++ pc1 ++ "but (Seq" ++ stm1 ++ 
--                                         stm2 ++ "has PC" ++ resultPC)
--                           }

--                     else return ()
--                 }

--       }

infer (Seq stm1 stm2) =
  do  {
        (_ :!: pc) <- get;

        infer stm1;

        (env :!: _) <- get;
        put (env :!: pc);

        infer stm2;
      } `catchError` (\_, e -> 
        -- If PC is High and Stm1/2 is typable in security contex High
        -- and Stm2/1 is only typable in the security contex Low 
        -- for subsumption rule Stm1/2 is typable in with Low.
                        case pc of
                          High ->
                            do  {
                                  (env :!: _) <- get;
                                  put (env :!: High);

                                  infer stm1;

                                  (env1 :!: _) <- get;
                                  put (env1 :!: High);

                                  infer stm2
                                } 
                          _ -> throwError e)


infer (If e stm1 stm2) =
  do  {
        lExp <- inferExpr e;

        (env :!: pc) <- get;
        put (env :!: lExp);

        --infer (Seq stm1 stm2)
        infer stm1;

        (env :!: _) <- get;
        put (env :!: lExp);

        infer stm2;



      }

