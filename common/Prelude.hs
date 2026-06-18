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
  , fmap2
  , traverse2
  , traverse2_
  , for2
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

fmap2 :: (Functor f, Functor g) => (a -> b) -> f (g a) -> f (g b)
fmap2 = fmap . fmap

traverse2
  :: (Traversable t1, Traversable t2, Applicative f)
  => (a -> f b)
  -> t1 (t2 a)
  -> f (t1 (t2 b))
traverse2 = traverse . traverse

traverse2_
  :: (Traversable t1, Traversable t2, Applicative f)
  => (a -> f b)
  -> t1 (t2 a)
  -> f ()
traverse2_ = void ... traverse2

for2
  :: (Traversable t1, Traversable t2, Applicative f)
  => t1 (t2 a)
  -> (a -> f b)
  -> f (t1 (t2 b))
for2 = flip traverse2
