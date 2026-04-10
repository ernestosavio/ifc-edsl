{-# LANGUAGE GADTs, StandaloneDeriving #-}

module Common where


-- Representacion de variables
type Variable = String

-- Representacion de expresiones
data Expr a where
  -- Valores constantes
  LitInt  :: Int -> Expr Int
  LitBool :: Bool -> Expr Bool

  -- Variables
  Var :: Variable -> Expr Int -- Solo variables enteras
  
  -- Operaciones
  -- Int
  UMinus ::Expr Int -> Expr Int
  Plus ::Expr Int -> Expr Int -> Expr Int
  Minus ::Expr Int -> Expr Int -> Expr Int
  Times ::Expr Int -> Expr Int -> Expr Int
  Div ::Expr Int -> Expr Int -> Expr Int

  -- Bool
  Lt ::Expr Int -> Expr Int -> Expr Bool
  Gt ::Expr Int -> Expr Int -> Expr Bool
  And ::Expr Bool -> Expr Bool -> Expr Bool
  Or ::Expr Bool -> Expr Bool -> Expr Bool
  Not ::Expr Bool -> Expr Bool
  Eq ::Expr Int -> Expr Int -> Expr Bool
deriving instance Show a => Show (Expr a)

-- Sentencias
data Stm =  Skip
         |  Ass   Variable  (Expr Int)
         |  Seq   Stm  Stm
         |  If    (Expr Bool) Stm Stm
         |  While (Expr Bool) Stm
         deriving Show

-- Estado del programa
--type Memory = [(Variable, Int)]

-- Entornos (Memoria del programa)
type Env = M.Map Variable Int

-- Errores
type Error = String

-- Security Levels
data L =  Low
       |  High

-- Program Counter
type PC = L


