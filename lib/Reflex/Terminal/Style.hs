module Reflex.Terminal.Style (IsStyle (..)) where

import System.Console.ANSI

class IsStyle s where
  getSGRs :: s -> [SGR]
  diffSGRs :: s -> s -> [SGR]
  blankStyle :: s
