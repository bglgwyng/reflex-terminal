{-# LANGUAGE ImpredicativeTypes #-}

import Control.Monad
import Control.Monad.Reader
import Data.Colour.Names
import Data.Colour.SRGB (sRGB)
import Data.Functor
import Data.Map.Strict qualified as M
import Data.Monoid
import Data.Ord
import Data.Text.IO qualified as T
import Data.These
import GHC.Records
import Reflex
import Reflex.Host.Headless
import Reflex.Terminal.Host
import Reflex.Terminal.Image
import Reflex.Terminal.Paint
import System.Console.ANSI
import System.Console.Input
import System.Exit (exitFailure)
import System.IO

main :: IO ()
main = do
  stdoutSupportsANSI <- hNowSupportsANSI stdout

  if stdoutSupportsANSI
    then do
      useAlternateScreenBuffer
      let
        guest ::
          ( MonadHeadlessApp t m
          , MonadReader r m
          , HasField "eInput" r (Event t KeyPress)
          , HasSize t m
          , Reflex t
          , Monad m
          ) =>
          m (Image t TrueColorPaint, Event t ())
        guest = do
          eInput <- asks (.eInput)

          box '.' (toStyle B) do
            (dHeight, dWidth) <- askSize

            height <- sample $ current dHeight
            dChildHeight :: Dynamic t Int <-
              foldDyn appEndo (height `div` 2) $
                uncurry (foldl (<>))
                  <$> alignPromptlyDyn
                    (Endo . (clamp . (0,)) <$> dHeight)
                    ( Endo
                        <$> fmapMaybe
                          ( \case
                              KeyPress KUp [] -> Just (subtract 1)
                              KeyPress KDown [] -> Just (+ 1)
                              _ -> Nothing
                          )
                          eInput
                    )

            width <- sample $ current dWidth
            dChildWidth :: Dynamic t Int <-
              foldDyn appEndo (width `div` 2) $
                uncurry (foldl (<>))
                  <$> alignPromptlyDyn
                    (Endo . (clamp . (0,)) <$> dWidth)
                    ( Endo
                        <$> fmapMaybe
                          ( \case
                              KeyPress KLeft [] -> Just (subtract 1)
                              KeyPress KRight [] -> Just (+ 1)
                              _ -> Nothing
                          )
                          eInput
                    )

            image <- vertical $
              do
                width <- dWidth
                height <- dHeight

                childHeight <- dChildHeight
                childWidth <- dChildWidth

                pure $
                  M.fromList
                    [
                      ( 0
                      ,
                        ( childHeight
                        , fmap (mapStyle toStyle) $
                            horizontal $
                              pure $
                                M.fromList
                                  [ (0, (childWidth, fill 'a' B))
                                  , (1, (width - childWidth, fill 'b' W))
                                  ]
                        )
                      )
                    ,
                      ( 1
                      ,
                        ( height - childHeight
                        , horizontal $
                            pure $
                              M.fromList
                                [ (0, (childWidth, fill 'c' TrueColorPaint{color = white, backgroundColor = green, underlining = True, italicized = False}))
                                , (1, (width - childWidth, fill 'd' TrueColorPaint{color = yellow, backgroundColor = magenta, underlining = False, italicized = True}))
                                ]
                        )
                      )
                    ]
            pure (image, void $ ffilter (== KeyPress (KChar 'c') [Ctrl]) eInput)

      runTerminal guest
      useNormalScreenBuffer
    else do
      T.hPutStrLn stderr "Standard output does not support 'ANSI' escape codes."
      exitFailure

alignPromptlyDyn :: (Reflex t) => Dynamic t a -> Event t b -> Event t (a, Maybe b)
alignPromptlyDyn d e =
  pushAlways
    ( \case
        This x -> pure (x, Nothing)
        That y -> sample (current d) <&> (,Just y)
        These x y -> pure (x, Just y)
    )
    (alignEventWithMaybe Just (updated d) e)

data BNW = B | W

toStyle :: BNW -> TrueColorPaint
toStyle B = TrueColorPaint{color = sRGB 1 1 1, backgroundColor = sRGB 0 0 0, underlining = False, italicized = False}
toStyle W = TrueColorPaint{color = sRGB 0 0 0, backgroundColor = sRGB 1 1 1, underlining = False, italicized = False}

instance IsPaint BNW where
  getSGRs B =
    [ SetRGBColor Foreground black
    , SetRGBColor Background white
    ]
  getSGRs W =
    [ SetRGBColor Foreground white
    , SetRGBColor Background black
    ]
  blankStyle = B
