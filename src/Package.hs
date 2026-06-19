module Package (getProjectInfo) where

import "this" Prelude

import Control.Monad.Extra                          (ifM)
import Data.ByteString                              qualified as ByteString
import Data.List                                    qualified as List
import Data.Map                                     (Map)
import Data.Map                                     qualified as Map
import Data.Set                                     (Set)
import Data.Set                                     qualified as Set
import Distribution.Compat.NonEmptySet              (toSet)
import Distribution.ModuleName                      hiding (ModuleName)
import Distribution.ModuleName                      qualified as Cabal
import Distribution.PackageDescription.Parsec
import Distribution.Parsec.Error
import Distribution.Parsec.Warning
import Distribution.Types.Benchmark
import Distribution.Types.BenchmarkInterface
import Distribution.Types.BuildInfo
import Distribution.Types.CondTree
import Distribution.Types.Dependency
import Distribution.Types.Executable
import Distribution.Types.GenericPackageDescription
import Distribution.Types.Library
import Distribution.Types.LibraryName
import Distribution.Types.PackageDescription        as Cabal
import Distribution.Types.PackageId                 as Cabal
import Distribution.Types.PackageName               hiding (PackageName)
import Distribution.Types.TestSuite                 as Cabal
import Distribution.Types.TestSuiteInterface        as Cabal
import Distribution.Types.UnqualComponentName       as Cabal
import Distribution.Utils.Path
import Language.Haskell.Extension
import System.Directory
import System.FilePath                              hiding ((<.>), (</>))

import Extensions
import Module
import Types


--------------------------------------------------------------------------------
-- API

getProjectInfo
  :: Maybe FilePath
  -> IO (PackageName, PackageInfo)
getProjectInfo source = do
  cabalFile <- findCabalFile source
  desc <- parseCabalFile cabalFile
  let
    projectRoot = takeDirectory cabalFile
    packageName = unPackageName $ pkgName $ package $ packageDescription desc
  mainLib     <- traverse (libraryComponent    projectRoot . fst . ignoreConditions) (maybeToList $ condLibrary desc)
  otherLibs   <- traverse (libraryComponent    projectRoot . fst . ignoreConditions . snd) (condSubLibraries desc)
  executables <- traverse (executableComponent projectRoot . fst . ignoreConditions . snd) (condExecutables desc)
  testSuites  <- traverse (testSuiteComponent  projectRoot . fst . ignoreConditions . snd) (condTestSuites desc)
  benchmarks  <- traverse (benchmarkComponent  projectRoot . fst . ignoreConditions . snd) (condBenchmarks desc)
  pure
    ( packageName
    , PackageInfo projectRoot $ mainLib <> otherLibs <> executables <> testSuites <> benchmarks
    )


--------------------------------------------------------------------------------
-- Locate

findCabalFile :: Maybe FilePath -> IO FilePath
findCabalFile = maybe locateFromCurrentPath locateFrom

checkIsCabal :: FilePath -> IO Bool
checkIsCabal path = do
  isAFile <- doesFileExist path
  let validExtension = takeExtension path == ".cabal"
  pure $ isAFile && validExtension

locateFromCurrentPath :: IO FilePath
locateFromCurrentPath = getCurrentDirectory >>= locateFrom

locateFrom :: FilePath -> IO FilePath
locateFrom path = do
  absolutePath <- canonicalizePath path
  ifM (checkIsCabal absolutePath) (pure absolutePath) do
    isFile <- doesFileExist      absolutePath
    isDir  <- doesDirectoryExist absolutePath
    if | isFile    -> go (takeDirectory absolutePath)
       | isDir     -> go absolutePath
       | otherwise -> error $ path ++ " is neither a directory nor a file?"
  where
    absoluteFiles dir =
      (fmap . fmap) (dir </>) (listDirectory dir)
    go dir =
      absoluteFiles dir >>= filterM checkIsCabal >>= \case
        [cabalFile] ->
          pure $ dir </> cabalFile
        [] ->
          if dir /= "/"
          then go (takeDirectory dir)
          else error $ "no cabal file found in " ++ path ++ " or above"
        files ->
          error $ "more than one cabal file: " ++ List.intercalate ", " files


--------------------------------------------------------------------------------
-- Parse

parseCabalFile :: FilePath -> IO GenericPackageDescription
parseCabalFile path = do
  content <- ByteString.readFile path
  let (warnings, result) = runParseResult $ parseGenericPackageDescription content
  traverse_ (putStrLn . showPWarning path) warnings
  case result of
    Right desc -> do
      pure desc
    Left (_, errors) -> do
      traverse_ (putStrLn . showPError path) errors
      error "aborting"


--------------------------------------------------------------------------------
-- Extract

libraryComponent :: FilePath -> Library -> IO (ComponentName, ComponentInfo)
libraryComponent projectRoot lib = do
  let
    bi = libBuildInfo lib
    component = fromLibraryName $ libName lib
  info <- makeComponent projectRoot bi Nothing (exposedModules lib)
  pure (component, info)

executableComponent :: FilePath -> Executable -> IO (ComponentName, ComponentInfo)
executableComponent projectRoot exe = do
  let
    bi = buildInfo exe
    component = PkgExecutable $ unUnqualComponentName $ exeName exe
  mainPath <- enforceFound component <$> locateMain projectRoot bi (modulePath exe)
  info <- makeComponent projectRoot bi (Just mainPath) []
  pure (component, info)

testSuiteComponent :: FilePath -> TestSuite -> IO (ComponentName, ComponentInfo)
testSuiteComponent projectRoot testSuite = do
  let
    bi = testBuildInfo testSuite
    component = PkgTestSuite $ unUnqualComponentName $ testName testSuite
  mainPath <- enforceFound component <$> case testInterface testSuite of
    TestSuiteExeV10 _ relativePath -> locateMain   projectRoot bi relativePath
    TestSuiteLibV09 _ moduleName   -> locateModule projectRoot bi moduleName
    TestSuiteUnsupported _         -> pure Nothing
  info <- makeComponent projectRoot bi (Just mainPath) []
  pure (component, info)

benchmarkComponent :: FilePath -> Benchmark -> IO (ComponentName, ComponentInfo)
benchmarkComponent projectRoot benchmark = do
  let
    bi = benchmarkBuildInfo benchmark
    component = PkgBenchmarks $ unUnqualComponentName $ benchmarkName benchmark
  mainPath <- enforceFound component <$> case benchmarkInterface benchmark of
    BenchmarkExeV10 _ relativePath -> locateMain projectRoot bi relativePath
    BenchmarkUnsupported _         -> pure Nothing
  info <- makeComponent projectRoot bi (Just mainPath) []
  pure (component, info)

enforceFound :: ComponentName -> Maybe FilePath -> FilePath
enforceFound component = fromMaybe $ error $ show component ++ ": main module not found"

fromLibraryName :: LibraryName -> ComponentName
fromLibraryName = \case
  LMainLibName    -> PkgMainLibrary
  LSubLibName ucn -> PkgSubLibrary $ unUnqualComponentName ucn

makeComponent
  :: FilePath
  -> BuildInfo
  -> Maybe FilePath
  -> [Cabal.ModuleName]
  -> IO ComponentInfo
makeComponent projectRoot bi mainPath modules = do
  let
    extensions = getExtensions bi
    dependencies = getDependencies bi
  modulesInfo <- Map.fromList . catMaybes <$> do
    for (modules <> otherModules bi) \m -> do
      filePath <- locateModule projectRoot bi m
      fmap2 (Cabal.components m,) $ traverse (extractImports extensions) filePath
  mainModuleInfo <- traverse (extractImports extensions) mainPath
  let
    sourceFiles = maybe id (Map.insert (Cabal.components main)) mainModuleInfo modulesInfo
  pure ComponentInfo {..}

getDependencies :: BuildInfo -> Map PackageName (Set ComponentName)
getDependencies bi = Map.fromList do
  Dependency packageName _ libs <- targetBuildDepends bi
  pure
    ( unPackageName packageName
    , Set.map fromLibraryName $ toSet libs
    )

getExtensions :: BuildInfo -> Set KnownExtension
getExtensions bi = foldl' (flip step) languageExts $ defaultExtensions bi
  where
    step = \case
      EnableExtension  extension -> Set.insert extension
      DisableExtension extension -> Set.delete extension
      UnknownExtension _         -> id
    languageExts =
      defaultExtensionsFromLanguage $ fromMaybe Haskell2010 $ defaultLanguage bi

locateMain
  :: FilePath
  -> BuildInfo
  -> RelativePath Source 'File
  -> IO (Maybe FilePath)
locateMain projectRoot bi relativePath =
  locatePath projectRoot bi main relativePath

locateModule
  :: FilePath
  -> BuildInfo
  -> Cabal.ModuleName
  -> IO (Maybe FilePath)
locateModule projectRoot bi moduleName =
  locatePath projectRoot bi moduleName (moduleNameSymbolicPath moduleName)

locatePath
  :: FilePath
  -> BuildInfo
  -> Cabal.ModuleName
  -> RelativePath Source 'File
  -> IO (Maybe FilePath)
locatePath projectRoot bi moduleName relativePath =
  verify . catMaybes <$> sequence do
    sourceDir <- hsSourceDirs bi
    extension <- ["hs", "lhs"]
    let filePath =
          interpretSymbolicPathAbsolute
            (AbsolutePath $ makeSymbolicPath projectRoot)
            (replaceExtensionSymbolicPath (sourceDir </> relativePath) extension)
    pure $ ifM (doesFileExist filePath) (pure $ Just filePath) (pure Nothing)
  where
    verify = \case
      [filePath] ->
        Just filePath
      [] ->
        Nothing
      _ ->
        error $ "more than one file found for module " ++ show moduleName
