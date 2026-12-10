module Reflex.Terminal.Paint (
  IsPaint (..),
  TrueColorPaint (..),
) where

import Data.Colour
import System.Console.ANSI

class IsPaint s where
  getSGRs :: s -> [SGR]
  diffSGRs :: s -> s -> [SGR]
  blankStyle :: s

data TrueColorPaint = TrueColorPaint
  { color :: Colour Float
  , backgroundColor :: Colour Float
  , underlining :: Bool
  , italicized :: Bool
  }

instance IsPaint TrueColorPaint where
  getSGRs paint =
    [ SetRGBColor Foreground paint.color
    , SetRGBColor Background paint.backgroundColor
    , SetUnderlining (if paint.underlining then SingleUnderline else NoUnderline)
    , SetItalicized paint.italicized
    ]
  diffSGRs paint1 paint2 =
    [SetRGBColor Foreground paint1.color | paint1.color /= paint2.color]
      <> [SetRGBColor Background paint1.backgroundColor | paint1.backgroundColor /= paint2.backgroundColor]
  blankStyle = TrueColorPaint{color = black, backgroundColor = black, italicized = False, underlining = False}
