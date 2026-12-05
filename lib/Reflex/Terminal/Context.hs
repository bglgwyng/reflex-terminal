{-# LANGUAGE FunctionalDependencies #-}

module Reflex.Terminal.Context where

import Control.Monad.Reader
import Reflex
import System.Console.Input

data TerminalContext t = TerminalContext
  { eInput :: Event t KeyPress
  , size :: (Dynamic t Int, Dynamic t Int)
  }

class (Monad m) => HasSize t m | m -> t where
  askSize :: m (Dynamic t Int, Dynamic t Int)
  localSize :: (Dynamic t Int, Dynamic t Int) -> m a -> m a

instance (Monad m) => HasSize t (ReaderT (TerminalContext t) m) where
  askSize = asks (.size)
  localSize size = local (\context -> context{size})
