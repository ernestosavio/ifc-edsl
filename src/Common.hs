module Common where
{-# LANGUAGE GADTs, StandaloneDeriving #-}


-- Representacion de variables
type Variable = String

-- Representacion de operaciones
data OpBin a where 
  BinInt  :: Int -> (Int -> Int -> Int)
  BinBool :: Bool -> (Bool -> Bool -> Bool)

data OpUn a where
  UnInt  :: Int -> (Int -> Int)
  UnBool :: Bool -> (Bool -> Bool)

-- Representacion de expresiones
data Expr a where
  -- Valores
  LitInt  :: Int -> Expr Int
  LitBool :: Bool -> Expr Bool

  -- Variables
  Var :: Variable -> Expr Int -- Solo variables enteras
  
  -- Operaciones
  OpBin :: OpBin a -> Expr a -> Expr a -> Expr a
  OpUn  :: OpUn a -> Expr a -> Expr a -> Expr a

deriving instance Show a => Show (Expr a)

-- Sentencias
data Stm =  Skip
         |  Ass   Variable  (Expr Int)
         |  Seq   Stm  Stm
         |  If    (Expr Bool) (Expr a) (Expr a)
         |  While (Expr Bool) Stm
         deriving Show

-- Valores
data Val =  Int 
         |  Bool
            deriving (Show, Eq)

-- Estado del programa
type Memory = [(Variable, Int)]

  
