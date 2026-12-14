{-# LANGUAGE GADTs, StandaloneDeriving, FlexibleContexts #-}
{-# LANGUAGE DeriveFunctor #-} -- Ver que hace

 
module Lang where

import            Common               ( Pos )
import qualified  Data.Map.Strict    as M


-- Representacion de variables
type Variable = String

-- Representacion de expresiones superficiales
data SExpr =
            -- Valores constantes
              SLitInt Int
            | SLitBool Bool
            -- Solo variables enteras
            | SVar Variable
            -- Operaciones
            | SBinaryOp SBinaryOp SExpr SExpr
            | SUnaryOp SUnaryOp SExpr
  deriving Show

data SBinaryOp =
              -- Int
                SAdd
              | STimes
              | SMinus
              | SDiv
              -- Bool
              | SLt
              | SGt
              | SAnd
              | SOr
              | SEq
              deriving Show

data SUnaryOp =
              -- Int
                SUMinus
              -- Bool
              | SNot
              deriving Show

-- Sentencias superficiales
data SStm info =  SSkip info
            |  SAss  info Variable SExpr
            |  SSeq   info (SStm info) (SStm info) 
            |  SIf    info SExpr (SStm info)(SStm info) 
            |  SWhile info SExpr(SStm info) 
            |  SPrint info String SExpr
            deriving Show


-- Representacion de expresiones
data Expr a where
  -- Valores constantes
  LitInt :: Int -> Expr Int
  LitBool :: Bool -> Expr Bool

  -- Variables
  Var :: Variable -> Expr Int -- Solo variables enteras
  
  -- Operaciones
  BinaryIntOp :: BinIntOp -> Expr Int -> Expr Int -> Expr Int
  BinaryRelOp :: BinRelOp -> Expr Int -> Expr Int -> Expr Bool
  BinaryBoolOp :: BinBoolOp -> Expr Bool -> Expr Bool -> Expr Bool
  UnaryIntOp :: UnIntOp -> Expr Int -> Expr Int
  UnaryBoolOp :: UnBoolOp -> Expr Bool -> Expr Bool
deriving instance Show (Expr a)

data BinIntOp =
  -- Int
    Add
  | Times
  | Minus
  | Div
  deriving Show

data BinRelOp =
    Lt
  | Gt
  | Eq
  deriving Show

data BinBoolOp =
  -- Bool
    And
  | Or
  deriving Show

data UnIntOp = 
  -- Int
  UMinus
  deriving Show

data UnBoolOp = 
  -- Bool
  Not
  deriving Show

-- Sentencias
data Stm info =  Skip info
         |  Ass   info Variable (Expr Int)
         |  Seq   info (Stm info) (Stm info) 
         |  If info    (Expr Bool) (Stm info) (Stm info) 
         |  While info (Expr Bool) (Stm info)
         |  Print info String (Expr Int)
         deriving Show

type SStatement = SStm Pos
type Statement = Stm Pos

type SDecls = [(Pos, Variable, L)]
type Decls = M.Map Variable L

-- Programa Superficial
data SProgram = SProgram SDecls SStatement
  deriving Show
-- Programa core
data Program = Program Decls Statement
  deriving Show


-- Entornos (Memoria del programa)
type Env = M.Map Variable Int

-- Errores
type Error = String

-- Security Levels
data L =  Low
       |  High
       deriving (Show, Eq)

-- Traza 
type Trace = [String]
