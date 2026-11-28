{-# LANGUAGE ImpredicativeTypes #-}

import Control.Arrow ((>>>))
import Control.Monad
import Control.Monad.Reader
import Data.Functor
import Data.Functor.Misc (Const2 (..))
import Data.Map.Strict qualified as M
import Data.Ord
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Reflex
import Reflex.Terminal.Host
import Reflex.Terminal.Image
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
      runTerminal do
        eInput <- asks (.eInput)
        size@(dHeight, dWidth) <- asks (.size)

        dChildHeight :: Dynamic t Int <-
          accumMDyn
            ( \x y -> do
                height <- sample $ current dHeight
                pure $ clamp (0, height - 2) $ x + y
            )
            (5 :: Int)
            ( leftmost
                [ ffilter (== KeyPress KUp []) eInput $> -1
                , ffilter (== KeyPress KDown []) eInput $> 1
                ]
            )
        dChildWidth :: Dynamic t Int <-
          accumMDyn
            ( \x y -> do
                width <- sample $ current dWidth
                pure $ clamp (0, width - 2) $ x + y
            )
            (5 :: Int)
            ( leftmost
                [ ffilter (== KeyPress KLeft []) eInput $> -1
                , ffilter (== KeyPress KRight []) eInput $> 1
                ]
            )

        let dContainer =
              box
                '.'
                (\size -> vertical (children size) size)
                size
            children :: (Reflex t) => (Dynamic t Int, Dynamic t Int) -> Dynamic t (M.Map Int ((Int, Renderer t)))
            children (dHeight, _) =
              distributeMapOverDynPure $
                M.fromList
                  [
                    ( 0
                    , do
                        childHeight <- dChildHeight

                        pure
                          ( childHeight
                          , \dSize@(_, dWidth) -> do
                              width <- dWidth
                              childWidth <- dChildWidth
                              horizontal (M.fromList [(0, (childWidth, fill 'a')), (1, (width - childWidth, fill 'b'))]) dSize
                          )
                    )
                  ,
                    ( 1
                    , do
                        height <- dHeight
                        childHeight <- dChildHeight
                        pure
                          ( height - childHeight
                          , \dSize@(_, dWidth) -> do
                              width <- dWidth
                              childWidth <- dChildWidth
                              horizontal (M.fromList [(0, (childWidth, fill 'c')), (1, (width - childWidth, fill 'd'))]) dSize
                          )
                    )
                  ]
        pure (dContainer, void $ ffilter (== KeyPress (KChar 'c') [Ctrl]) eInput)
      useNormalScreenBuffer
    else do
      T.hPutStrLn stderr "Standard output does not support 'ANSI' escape codes."
      exitFailure
