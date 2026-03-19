{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE PatternSynonyms #-}

{- |

Internal module that re-exports the regular prelude, plus some common useful
functions.

-}

module Prelude
  ( module P
  , pass
  , (...)
  ) where


-- re-exports

import Control.Monad          as P
import Control.Monad.IO.Class as P
import Data.Foldable          as P (asum, fold, foldMap', foldlM, foldrM, for_,
                                    toList, traverse_)
import Data.Function          as P (on, (&))
import Data.Functor           as P (($>), (<&>))
import Data.Hashable          as P (Hashable)
import Data.HashMap.Strict    as P (HashMap, mapKeys)
import Data.HashSet           as P (HashSet)
import Data.Maybe             as P (catMaybes, fromMaybe, isJust, isNothing,
                                    listToMaybe, mapMaybe, maybeToList)
import Data.Ord               as P (comparing)
import Data.Semigroup         as P (Semigroup (..))
import Data.Text              as P (Text)
import Data.Traversable       as P (for)
import Data.Void              as P (Void, absurd)
import "base" Prelude         as P hiding (lookup)


(...) :: (c -> d) -> (a -> b -> c) -> (a -> b -> d)
f ... g = \x y -> f (g x y)
infixr 8 ...

pass :: Applicative m => m ()
pass = pure ()
