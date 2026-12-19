module Common.Debugging where

import Common.Geometry (Point, renderVectorMap, renderVectorSet)
import qualified Data.Map as M
import qualified Data.Set as S
import Debug.Trace (traceShow)
import GHC.IO.Unsafe (unsafePerformIO)
import Data.Function ((&))

{-# NOINLINE traceLns #-}
traceLns :: String -> a -> a
traceLns string expr =
  unsafePerformIO $ do
    putStrLn string
    return expr

{-# NOINLINE traceVectorMap #-}
traceVectorMap :: M.Map Point Char -> a -> a
traceVectorMap vm = traceLns (renderVectorMap vm)

traceVectorSet :: S.Set Point -> a -> a
traceVectorSet vs = traceLns (renderVectorSet vs)

traceShowIf :: (Show a) => Bool -> a -> b -> b
traceShowIf pred showable rest =
  if pred
    then traceShow showable rest
    else rest

{-# NOINLINE traceLnsM #-}
traceLnsM :: (Applicative f) => String -> f ()
traceLnsM s = pure () & traceLns s
