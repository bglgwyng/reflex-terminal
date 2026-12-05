{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE ImpredicativeTypes #-}

module Reflex.Terminal.Image (
  HasSize (..),
  Image,
  box,
  horizontal,
  vertical,
  fill,
)
where

import Control.Arrow
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Text.IO ()
import Data.Traversable
import Reflex
import Reflex.Network
import Reflex.Terminal.Context (HasSize (..))
import Reflex.Terminal.Prelude

type Image t = Dynamic t [Dynamic t T.Text]

fill :: (Reflex t, HasSize t m) => Char -> m (Image t)
fill ch = do
  (dHeight, dWidth) <- askSize
  pure $ dHeight <&> (`replicate` (dWidth <&> T.pack . (`replicate` ch)))

box :: forall t m a. (Reflex t, HasSize t m) => Char -> m (Image t, a) -> m (Image t, a)
box char body = do
  (dHeight :: Dynamic t Int, dWidth) <- askSize
  let horizontalBar = dWidth <&> T.pack . (`replicate` char)

  first
    ( fmap
        ( ( cons horizontalBar . (`snoc` horizontalBar)
              <$> fmap (fmap (T.cons char . (`T.snoc` char)))
          )
        )
    )
    <$> localSize (dHeight - 2, dWidth - 2) body

-- TODO: add clipping
horizontal ::
  forall t m k.
  (Reflex t, HasSize t m, MonadHold t m, NotReady t m, PostBuild t m, Adjustable t m) =>
  Dynamic t (M.Map k (Int, m (Image t))) -> m ((Image t))
horizontal dChildren = do
  (dHeight, dWidth) <- askSize

  let build children = do
        (`concatHorizontal` dPadding)
          . foldr1 concatHorizontal
          <$> for (M.elems children) \(width, child) -> do
            localSize ((dHeight, pure width)) child
       where
        bodyWidth = sum $ fst <$> M.elems children
        dPadWidth = dWidth - pure bodyWidth
        dPadding = (`replicate` ((`T.replicate` " ") <$> dPadWidth)) <$> dHeight

  children0 <- sample (current dChildren)
  join <$> networkHold (build children0) (build <$> updated dChildren)
 where
  concatHorizontal = zipDynWith (zipWith (<>))

-- TODO: add clipping
vertical ::
  forall t m k.
  (Reflex t, HasSize t m, MonadHold t m, NotReady t m, PostBuild t m, Adjustable t m) =>
  Dynamic t (M.Map k (Int, m (Image t))) -> m (Image t)
vertical dChildren = do
  (dHeight, dWidth) <- askSize

  let build children = do
        (<> dPadding) . fmap join . distributeListOverDyn
          <$> for (M.elems children) \(height, child) -> do
            localSize ((pure height, dWidth)) child
       where
        bodyHeight = sum $ fst <$> M.elems children
        dPadHeight = dHeight - pure bodyHeight
        dPadding = (`replicate` ((`T.replicate` " ") <$> dWidth)) <$> dPadHeight

  children0 <- sample (current dChildren)
  join <$> networkHold (build children0) (build <$> updated dChildren)
