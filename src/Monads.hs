module Monads where

-- import    Common



-- -- Clases de mónadas que proveen las operaciones necesarias
-- -- para implementar los evaluadores.
-- class (Monad m) => MonadState m where
--   -- Busca el valor de una variable
--   lookup :: Variable -> m Int
--   -- Cambia el valor de una variable
--   update :: Variable -> Int -> m ()

-- class (Monad m) => MonadError m where
--   -- Lanza un error
--   throw :: Error -> m a

-- class (Monad m, Monad (t m)) => MonadTrans t where
--   lift :: m a -> t m a
