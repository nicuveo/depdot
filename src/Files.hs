module Files (enumerateTree) where

import "this" Prelude

import Control.Monad.Extra
import System.Directory
import System.FilePath

import Types


enumerateTree :: MonadIO m => FilePath -> m [(Module, FilePath)]
enumerateTree root = do
  unlessM (liftIO $ doesDirectoryExist root) do
    error "folder does not exist"
  liftIO (go "") <&> map \path -> (moduleName path, root </> path)
  where
    go path = do
      isDir <- doesDirectoryExist (root </> path)
      if isDir
      then do
        fmap concat $ traverse (go . (path </>)) =<< listDirectory (root </> path)
      else pure do
        guard $ takeExtension path `elem` [".hs", ".lhs"]
        pure path
