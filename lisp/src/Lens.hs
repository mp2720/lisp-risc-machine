{-# LANGUAGE RankNTypes #-}
module Lens (Lens, lens, view, set, over, field, zoom) where

import qualified Control.Lens.Basic as Basic
import Control.Lens.Basic (view, set, over, field)
import State (State(..))

type Lens s a = Basic.Lens s s a a

lens :: (s -> a) -> (s -> a -> s) -> Lens s a
lens get put f s = fmap (put s) (f (get s))

zoom :: Lens s t -> State t r -> State s r
zoom l action = State $ \s ->
  let (r, t') = runState action (view l s)
  in (r, set l t' s)
