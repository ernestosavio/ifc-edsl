{-# LANGUAGE GADTs, StandaloneDeriving, FlexibleContexts #-}

module Common where

import qualified  Data.Map.Strict    as M


-- Representacion de variables
type Variable = String

-- Representacion de expresiones
data Expr a where
  -- Valores constantes
  LitInt    :: Int -> Expr Int
  LitBTrue  :: Expr Bool
  LitBFalse :: Expr Bool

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

-- Entornos (Memoria del programa)
type Env = M.Map Variable Int

-- Errores
type Error = String

-- Security Levels
data L =  Low
       |  High
       deriving (Show, Eq)

-- Program Counter
type PC = L


-- Traza 
type Trace = [String]

-- Expresiones tipadas
type TypedEnv = M.Map Variable L
