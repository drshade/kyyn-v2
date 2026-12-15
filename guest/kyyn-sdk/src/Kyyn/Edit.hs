{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
module Kyyn.Edit
  ( Edit
  , get, gets, put, modify, zoom, modifying, assigning, refuse
  , module Kyyn.Optics
  ) where


import Control.Monad.Trans.State.Strict (StateT(..), get, gets, put, modify)
import Kyyn.Types.Diagnostic (Diagnostic)
import Kyyn.Types.Evolution (EvolutionFailure(..))
import Kyyn.Optics

-- | A state edit that can fail with evolution diagnostics.
type Edit s = StateT s (Either EvolutionFailure)

-- | Stop this edit with diagnostics; no partial edited value is returned.
refuse :: [Diagnostic] -> Edit s a
refuse diagnostics = StateT (\_ -> Left (EvolutionFailure diagnostics))

-- | Run an edit against a nested part of the state selected by an optic.
zoom :: Lens' s a -> Edit a r -> Edit s r
zoom optic action = StateT $ \source -> do
  (result, target) <- runStateT action (view optic source)
  pure (result, set optic target source)

-- | Transform a nested value selected by an optic.
modifying :: Lens' s a -> (a -> a) -> Edit s ()
modifying optic transform = modify (over optic transform)

-- | Replace a nested value selected by an optic.
assigning :: Lens' s a -> a -> Edit s ()
assigning optic value = modify (set optic value)
