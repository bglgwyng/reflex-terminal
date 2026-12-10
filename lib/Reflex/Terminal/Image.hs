{-# LANGUAGE PatternSynonyms #-}

module Reflex.Terminal.Image (
  HasSize (..),
  Image,
  pattern MkSpan,
  Span (..),
  box,
  horizontal,
  vertical,
  fill,
  mapStyle,
)
where

import Control.Arrow
import Data.Char.WCWidth (wcwidth)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Text.IO ()
import Data.Traversable
import Reflex
import Reflex.Network
import Reflex.Terminal.Context (HasSize (..))
import Reflex.Terminal.Paint
import Reflex.Terminal.Prelude

data Span s = Span {style :: s, text :: T.Text, width :: Int} deriving (Functor, Show)

pattern MkSpan :: s -> T.Text -> Span s
pattern MkSpan{style, text} <- Span{text, style}
  where
    MkSpan style text = Span{text, width = foldl' ((. wcwidth) . (+)) 0 (T.unpack text), style}

blank :: (IsPaint s) => Int -> Span s
blank length = MkSpan{style = blankStyle, text = T.replicate length " "}

type Image t s = Dynamic t [Dynamic t [(Span s)]]

mapStyle :: (Reflex t) => (s -> s') -> Image t s -> Image t s'
mapStyle = fmap . fmap . fmap . fmap . fmap

fill :: (Reflex t, HasSize t m) => Char -> s -> m (Image t s)
fill ch style = do
  (dHeight, dWidth) <- askSize
  pure $ dHeight <&> (`replicate` (dWidth <&> pure . MkSpan style . T.pack . (`replicate` ch)))

box :: forall t m s a. (Reflex t, HasSize t m) => Char -> s -> m (Image t s, a) -> m (Image t s, a)
box char style body = do
  (dHeight :: Dynamic t Int, dWidth) <- askSize
  let horizontalBar = dWidth <&> pure . MkSpan style . T.pack . (`replicate` char)

  first
    ( fmap
        ( ( --
            (horizontalBar `cons`)
              <$> (fmap . fmap)
                ( (MkSpan{style, text = T.singleton char} `cons`)
                    . (`snoc` MkSpan{style, text = T.singleton char})
                )
                <&> (`snoc` horizontalBar)
          )
        )
    )
    <$> localSize (dHeight - 2, dWidth - 2) body

-- TODO: add clipping
horizontal ::
  forall t m s k.
  (Reflex t, HasSize t m, MonadHold t m, NotReady t m, PostBuild t m, Adjustable t m, IsPaint s) =>
  Dynamic t (M.Map k (Int, m ((Image t s)))) -> m ((Image t s))
horizontal dChildren = do
  (dHeight, dWidth) <- askSize

  let build :: M.Map k (Int, m ((Image t s))) -> m (Image t s)
      build children =
        do
          (`concatHorizontal` dPadding)
            . foldr1 concatHorizontal
            <$> for (M.elems children) \(width, child) -> do
              localSize ((dHeight, pure width)) child
       where
        bodyWidth = sum $ fst <$> M.elems children
        dPadWidth = dWidth - pure bodyWidth
        dPadding :: Image t s = (`replicate` (pure . blank <$> dPadWidth)) <$> dHeight

  children0 <- sample (current dChildren)
  join <$> networkHold (build children0) (build <$> updated dChildren)
 where
  concatHorizontal :: Image t s -> Image t s -> Image t s
  concatHorizontal = zipDynWith (zipWith (<>))

-- TODO: add clipping
vertical ::
  forall t m s k.
  (Reflex t, HasSize t m, MonadHold t m, NotReady t m, PostBuild t m, Adjustable t m, IsPaint s) =>
  Dynamic t (M.Map k (Int, m (Image t s))) -> m (Image t s)
vertical dChildren = do
  (dHeight, dWidth) <- askSize

  let build :: M.Map k (Int, m ((Image t s))) -> m (Image t s)
      build children = do
        (<> dPadding)
          . fmap join
          . distributeListOverDyn
          <$> for (M.elems children) \(height, child) -> do
            localSize ((pure height, dWidth)) child
       where
        bodyHeight = sum $ fst <$> M.elems children
        dPadHeight = dHeight - pure bodyHeight
        dPadding :: Image t s = (`replicate` (pure . blank <$> dWidth)) <$> dPadHeight

  children0 <- sample (current dChildren)
  join <$> networkHold (build children0) (build <$> updated dChildren)
