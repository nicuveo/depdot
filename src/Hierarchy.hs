module Hierarchy where

import "this" Prelude      hiding (mod)

import Data.HashMap.Strict qualified as M

import Types


type Hierarchy = HashMap [Component] Folder
type Files     = HashMap  Component  File

data Folder = Folder Files Hierarchy
  deriving Show

data File = File Module [Module]
  deriving Show

singleton :: Module -> [Module] -> Hierarchy
singleton mod deps = M.singleton [] (go mod)
  where
    go = \case
      []    -> error "empty module"
      [m]   -> Folder (M.singleton m $ File mod deps) M.empty
      (f:p) -> Folder M.empty (M.singleton [f] $ go p)

combine :: Hierarchy -> Hierarchy -> Hierarchy
combine = M.unionWith \(Folder f1 h1) (Folder f2 h2) -> Folder (f1 <> f2) (combine h1 h2)

merge :: [Hierarchy] -> Hierarchy
merge = foldl' combine mempty

simplify :: Hierarchy -> Hierarchy
simplify = shrink . fmap go
  where
    go (Folder f h) = Folder f (simplify h)
    shrink h
      | M.size h == 1
      , [(f, Folder fs h')] <- M.toList h
      , M.null fs
      = M.fromList do
          (k, v) <- M.toList h'
          pure (f <> k, v)
      | otherwise = h
