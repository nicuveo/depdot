module Hierarchy (makeHierarchy) where

import "this" Prelude      hiding (mod)

import Data.HashMap.Strict qualified as HashMap
import Data.Map            qualified as Map
import Data.Set            (Set)
import Data.Set            qualified as Set

import Types


--------------------------------------------------------------------------------
-- Public API

makeHierarchy :: HashMap PackageName PackageInfo -> Hierarchy
makeHierarchy packages =
  flip HashMap.mapWithKey packages \packageName PackageInfo {..} ->
    HashMap.fromList $ do
      (componentName, componentInfo) <- components
      let trees = do
            (moduleName, moduleInfo) <- Map.toList $ sourceFiles componentInfo
            pure $ visit
              packages
              packageName
              componentName
              componentInfo
              moduleName
              moduleInfo
      pure (componentName, simplify $ merge trees)


--------------------------------------------------------------------------------
-- Internal

visit
  :: HashMap PackageName PackageInfo
  -> PackageName
  -> ComponentName
  -> ComponentInfo
  -> ModuleName
  -> ModuleInfo
  -> FileTree
visit
  packages
  packageName
  componentName
  componentInfo
  moduleName
  ModuleInfo {..} = singleton moduleName
    $ Set.fromList
    $ mapMaybe (resolve packages packageName componentName componentInfo)
    $ imports

resolve
  :: HashMap PackageName PackageInfo
  -> PackageName
  -> ComponentName
  -> ComponentInfo
  -> ImportInfo
  -> Maybe Dependency
resolve
  packages
  packageName
  componentName
  componentInfo
  importInfo
  = case importPackage importInfo of
      Unspecified -> asum do
        (candidateName, candidateInfo) <- HashMap.toList packages
        guard $ (candidateName == packageName) || (candidateName `Map.member` dependencies componentInfo)
        pure $ resolveComponent candidateName candidateInfo
      This -> do
        packageInfo <- HashMap.lookup packageName packages
        resolveComponent packageName packageInfo
      Other otherPackageName -> do
        guard $ otherPackageName `HashMap.member` packages
        pure $ OtherPackage otherPackageName
  where
    resolveComponent thisPkgName thisPkgInfo = asum do
      (candidateName, candidateInfo) <- components thisPkgInfo
      guard $ importModule importInfo `Map.member` sourceFiles candidateInfo
      pure $ Just $
        if | thisPkgName /= packageName     -> OtherPackage thisPkgName
           | candidateName /= componentName -> OtherComponent candidateName
           | otherwise                      -> OtherModule (importModule importInfo)


singleton :: ModuleName -> Set Dependency -> FileTree
singleton mod deps = HashMap.singleton [] (go mod)
  where
    go = \case
      []    -> error "empty module"
      [m]   -> Folder (HashMap.singleton m deps) HashMap.empty
      (f:p) -> Folder HashMap.empty (HashMap.singleton [f] $ go p)

combine :: FileTree -> FileTree -> FileTree
combine = HashMap.unionWith \(Folder f1 h1) (Folder f2 h2) -> Folder (f1 <> f2) (combine h1 h2)

merge :: [FileTree] -> FileTree
merge = foldl' combine mempty

simplify :: FileTree -> FileTree
simplify = shrink . fmap go
  where
    go (Folder f h) = Folder f (simplify h)
    shrink h
      | HashMap.size h == 1
      , [(f, Folder fs h')] <- HashMap.toList h
      , HashMap.null fs
      = HashMap.fromList do
          (k, v) <- HashMap.toList h'
          pure (f <> k, v)
      | otherwise = h
