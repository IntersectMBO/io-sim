-- A loop which walks an evaluated trace does not allocate, so GHC would put no
-- yield point in it: without one, an asynchronous exception (e.g. of
-- `System.Timeout.timeout`) could not interrupt it, e.g. on a cyclic trace.
-- The flag is set only for this module, so that it does not affect any other
-- code.
{-# OPTIONS_GHC -fno-omit-yields #-}

module Control.Monad.IOSim.TraceEnd (traceEnd) where

import Data.List.Trace (Trace (..))

-- | The end of a trace: walks it to its `Nil`.
--
traceEnd :: Trace a b -> a
traceEnd (Cons _ t) = traceEnd t
traceEnd (Nil a)    = a
