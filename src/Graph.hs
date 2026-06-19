{-# LANGUAGE TemplateHaskell #-}

module Graph (render) where

import "this" Prelude      hiding (mod)

import Control.Lens
import Control.Monad.State
import Data.HashMap.Strict qualified as HashMap
import Data.Set            qualified as Set
import Data.Text           qualified as Text
import Text.Dot
import TextBuilder         qualified as TB

import Types


--------------------------------------------------------------------------------
-- Internal

data Link = Link Direction Kind
  deriving (Show, Eq, Ord)

data Direction = Forward | Back | Both
  deriving (Show, Eq, Ord)

data Kind
  = Modules
  | Components
  | Packages
  deriving (Show, Eq, Ord)

data FolderKind
  = ClusterFolder
  | NodeFolder
  deriving (Show, Eq, Ord)

data RenderState = RenderState
  { _rsLinks            :: HashMap (Text, Text) Link
  , _rsFolders          :: HashMap ModuleName FolderKind
  , _rsCurrentPackage   :: Text
  , _rsCurrentComponent :: Text
  , _rsCurrentFolder    :: ModuleName
  }

makeLenses ''RenderState

type RenderM = DotT (State RenderState)

initialState :: RenderState
initialState = RenderState HashMap.empty HashMap.empty "" "" []

packageLabel :: PackageName -> Text
packageLabel = Text.pack

packageTag :: PackageName -> Text
packageTag = packageLabel

componentLabel :: ComponentName -> Text
componentLabel = \case
  PkgMainLibrary  -> Text.pack $ "lib:"
  PkgSubLibrary s -> Text.pack $ "lib:"   ++ s
  PkgExecutable s -> Text.pack $ "exe:"   ++ s
  PkgTestSuite  s -> Text.pack $ "test:"  ++ s
  PkgBenchmarks s -> Text.pack $ "bench:" ++ s

componentTag :: ComponentName -> RenderM Text
componentTag componentName = do
  currentPackage <- lift $ use rsCurrentPackage
  pure $ currentPackage <> "::" <> componentLabel componentName

moduleLabel :: ModuleName -> Text
moduleLabel = Text.intercalate "." . map Text.pack

moduleTag :: ModuleName -> RenderM Text
moduleTag moduleName = do
  currentComponent <- lift $ use rsCurrentComponent
  pure $ currentComponent <> "::" <> moduleLabel moduleName

findFolders :: ModuleName -> ModuleName -> Maybe (ModuleName, ModuleName)
findFolders = go []
  where
    go prefix = curry \case
      (x:l, y:r)
        | x == y -> go (prefix ++ [x]) l r
        | x /= y -> Just (prefix ++ [x], prefix ++ [y])
      _ -> Nothing

addLink :: Kind -> Text -> Text -> RenderM ()
addLink kind l r
  | l > r     = go (r, l) Back
  | otherwise = go (l, r) Forward
  where
    go ids d = do
      lift $ rsLinks %= HashMap.insertWith merge ids (Link d kind)
      -- traceM $ "registered link: " <> Text.unpack l <> " <-> " <> Text.unpack r
    merge (Link d1 k1) (Link d2  k2)
      | k1 /= k2  = error "incomatible edges"
      | d1 == d2  = Link d1 k1
      | otherwise = Link Both k1

registerFolder
  :: ModuleName
  -> RenderM ()
registerFolder m = do
  lift $ rsFolders %= HashMap.insertWith (flip const) m NodeFolder
  go (init m)
  where
    go [] = pass
    go mn = do
      lift $ rsFolders %= HashMap.insert mn ClusterFolder
      go (init mn)

visitFile
  :: Dependency
  -> RenderM ()
visitFile (OtherPackage otherPackageName) = do
  l <- lift $ use rsCurrentPackage
  let r = packageTag otherPackageName
  addLink Packages l r
visitFile (OtherComponent otherComponentName) = do
  l <- lift $ use rsCurrentComponent
  r <- componentTag otherComponentName
  addLink Components l r
visitFile (OtherModule otherModuleName) = do
  currentFolder <- lift $ use rsCurrentFolder
  for_ (findFolders currentFolder (init otherModuleName)) \(l, r) -> do
    registerFolder l
    registerFolder r
    join $ addLink Modules <$> moduleTag l <*> moduleTag r

findLinks
  :: ModuleName
  -> ModuleName
  -> Folder
  -> RenderM ()
findLinks parentName moduleName (Folder files subFolders) = do
  let fullName = parentName ++ moduleName
  lift $ rsCurrentFolder .= fullName
  traverse_ (traverse_ visitFile . Set.toList) files
  void $ HashMap.traverseWithKey (findLinks fullName) subFolders

visitFolder
  :: ModuleName
  -> ModuleName
  -> Folder
  -> RenderM ()
visitFolder parentName moduleName (Folder _ subFolders) = do
  let
    fullName = parentName ++ moduleName
    name = moduleLabel moduleName
  tag <- moduleTag fullName
  if null fullName
  then do
    void $ HashMap.traverseWithKey (visitFolder fullName) subFolders
  else do
    lift (uses rsFolders $ HashMap.lookup fullName) >>= traverse_ \folderType -> do
      case folderType of
        NodeFolder -> do
          node name
          its shape ?= "box"
        ClusterFolder -> do
          cluster_ do
            its label ?= name
            its labelloc  ?= "t"
            its labeljust ?= "l"
            void $ HashMap.traverseWithKey (visitFolder fullName) subFolders
      registerItAs tag
      its fontsize  ?= "12"
      its fontname  ?= "Helvetica"
      its fillcolor ?= "white"
      its style     ?= "filled"

visitComponent
  :: ComponentName
  -> FileTree
  -> RenderM ()
visitComponent componentName componentInfo = do
  let name = componentLabel componentName
  tag <- componentTag componentName
  lift $ rsCurrentComponent .= tag
  lift $ rsFolders .= HashMap.empty
  void $ HashMap.traverseWithKey (findLinks []) componentInfo
  lift (uses rsFolders $ HashMap.null) >>= \case
    True -> do
      node name
      its shape ?= "box"
    False -> do
      cluster_ do
        its label ?= name
        its labelloc  ?= "t"
        its labeljust ?= "l"
        void $ HashMap.traverseWithKey (visitFolder []) componentInfo
  its fontsize  ?= "14"
  its fontname  ?= "Helvetica"
  its style     ?= "filled"
  its penwidth  ?= "1"
  its pencolor  ?= "black"
  its color     ?= case componentName of
    PkgMainLibrary  -> "#f2e2ff"
    PkgSubLibrary _ -> "#ffdef2"
    PkgExecutable _ -> "#e2eeff"
    PkgTestSuite  _ -> "#ddfffc"
    PkgBenchmarks _ -> "#ffffe3"
  registerItAs tag

visitPackage
  :: PackageName
  -> PackageTree
  -> RenderM ()
visitPackage packageName packageInfo = do
  let
    name = packageLabel packageName
    tag  = packageTag   packageName
  lift $ rsCurrentPackage .= tag
  cluster_ do
    its label     ?= name
    its labelloc  ?= "t"
    its labeljust ?= "l"
    its style     ?= "dashed"
    its pencolor  ?= "grey"
    its penwidth  ?= "2"
    its fontsize  ?= "18"
    its fontname  ?= "Helvetica-Oblique"
    void $ HashMap.traverseWithKey visitComponent packageInfo
  registerItAs tag

visitLink
  :: (Text, Text)
  -> Link
  -> RenderM ()
visitLink (l, r) (Link d kind) = do
  retrieve l --> retrieve r
  case d of
    Forward -> do
      its dir ?= "forward"
    Back -> do
      its dir ?= "back"
    Both -> do
      its dir ?= "both"
      its color ?= "red"
  case kind of
    Modules -> do
      its weight ?= "1"
    Components -> do
      its weight ?= "2"
    Packages -> do
      its weight ?= "3"


--------------------------------------------------------------------------------
-- API

render :: Hierarchy -> Text
render hierarchy =
  TB.toText $ flip evalState initialState $ strictDigraphT do
    defaults Cluster . margin ?= "32"
    its overlap     ?= "false"
    its splines     ?= "true"
    its concentrate ?= "true"
    cluster_ do
      its style ?= "invis"
      void $ HashMap.traverseWithKey visitPackage hierarchy
      void $ HashMap.traverseWithKey visitLink =<< lift (use rsLinks)
