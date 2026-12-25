module Part7.Stateful (stopIfT) where

import Control.Monad.State.Strict (StateT(..))
import Part7.Parser (Parser, stopIf)

stopIfT :: Parser a -> b -> StateT s Parser b -> StateT s Parser b
stopIfT end result next = StateT $ \s ->
  stopIf end (result, s) (runStateT next s)
