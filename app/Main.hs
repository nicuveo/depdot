module Main where

import "this" Prelude

import Data.HashMap.Strict qualified as M
import Data.HashSet        qualified as S
import Data.List           qualified as L
import Data.Text.IO        qualified as T
import System.Environment

import Files
import Graph
import Hierarchy
import Parse
import Types


main :: IO ()
main = do
  folders <- getArgs
  allFiles <- concat <$> traverse enumerateTree folders
  parsedImports <- (traverse . traverse) parseImports allFiles
  let
    localModules = S.fromList $ map fst parsedImports
    filteredImports = (fmap . fmap) (restrictTo localModules) parsedImports
    hierarchy = simplify $ merge $ map (uncurry singleton) filteredImports
  -- display "" hierarchy
  T.putStrLn $ renderFolders hierarchy (M.fromList filteredImports)

restrictTo :: HashSet Module -> [Module] -> [Module]
restrictTo known = filter (`S.member` known)

display :: String -> Hierarchy -> IO ()
display indent h = do
  void $ flip M.traverseWithKey h \name (Folder fs h') -> do
    putStrLn $ indent ++ (L.intercalate "." name) ++ ":"
    for_ (M.keys fs) \f -> do
      putStrLn $ "  " ++ indent ++ f
    display ("  " ++ indent) h'
