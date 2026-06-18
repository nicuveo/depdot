module Main where

import "this" Prelude

import Data.HashMap.Strict qualified as HashMap
import Data.Text.IO        qualified as Text
import Options.Applicative hiding (action)

import Graph
import Hierarchy
import Package


--------------------------------------------------------------------------------
-- Options

data Options = Options
  { cabalFiles :: [FilePath]
  }

optionsParser :: Parser Options
optionsParser = do
  cabalFiles <- many $ strArgument $ mconcat
    [ help "cabal file or folder"
    ]
  pure Options {..}

programOptions :: ParserInfo Options
programOptions = info (optionsParser <**> helper) fullDesc


--------------------------------------------------------------------------------
-- Main

usage :: IO ()
usage = Text.putStrLn "\
\usage:\
\\n    depdot\
\\n    depdot [folder or cabal file...]\
\"

main :: IO ()
main = do
  Options {..} <- execParser programOptions
  packages <- HashMap.fromList <$> case cabalFiles of
    []    -> pure <$> getProjectInfo Nothing
    paths -> traverse (getProjectInfo . Just) paths
  Text.putStrLn $ render $ makeHierarchy packages

{-
  for_ (HashMap.toList $ makeHierarchy packages) \(packageName, packageInfo) -> do
    putStrLn $ packageName ++ ":"
    for_ (HashMap.toList packageInfo) \(componentName, componentInfo) -> do
      putStrLn $ "  " ++ show componentName ++ ":"
      printFileTree 4 componentInfo



printFileTree :: Int -> FileTree -> IO ()
printFileTree indent fileTree = do
  for_ (HashMap.toList fileTree) \(moduleName, folder) -> do
    putStrLn $ replicate indent ' ' ++ List.intercalate "." moduleName ++ ":"
    printFolder (indent+2) folder

printFolder :: Int -> Folder -> IO ()
printFolder indent (Folder files fileTree) = do
  for_ (HashMap.toList files) \(fileName, deps) -> do
    putStrLn $ replicate indent ' ' ++ fileName ++ " -> " ++ show deps
  printFileTree indent fileTree
-}


{-
  let hierarchy = fmap makeHierarchy packages
  for_ (HashMap.toList hierarchy) \(p, pt) -> do
    putStrLn $ "package " ++ p ++ ":"
    for_ (HashMap.toList pt) \(cn, ComponentInfo _ t) -> do
      putStrLn $ "  " ++ show cn ++ ":"
      go "    " t
  where
    go i t =
      for_ (HashMap.toList t) \(mn, Folder ff ft) -> do
        putStrLn $ i ++ show mn ++ ":"
        for_ (HashMap.keys ff) \e ->
          putStrLn $ i ++ "  " ++ e
        go (i ++ "  ") ft
  -}

{-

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
-}
