module Types where

import "this" Prelude

import Data.Map
import Data.Set
import GHC.Generics
import Language.Haskell.Extension


-----------------------------------------------------------------------------------------
-- Parsed package information

type PackageName = String

data PackageInfo = PackageInfo
  { rootFolder :: FilePath
  , components :: [(ComponentName, ComponentInfo)]
  }
  deriving (Show)

data ComponentName
  = PkgMainLibrary
  | PkgSubLibrary String
  | PkgExecutable String
  | PkgTestSuite  String
  | PkgBenchmarks String
  deriving (Show, Eq, Ord, Generic)

instance Hashable ComponentName

data ComponentInfo = ComponentInfo
  { extensions   :: Set KnownExtension
  , sourceFiles  :: Map ModuleName ModuleInfo
  , dependencies :: Map PackageName (Set ComponentName)
  }
  deriving (Show)

type ModuleName = [Element]
type Element    = String

data ModuleInfo = ModuleInfo
  { sourcePath :: FilePath
  , imports    :: [ImportInfo]
  }
  deriving (Show)

data ImportPackage
  = Unspecified
  | This
  | Other PackageName
  deriving (Show)

data ImportInfo = ImportInfo
  { importPackage :: ImportPackage
  , importModule  :: ModuleName
  }
  deriving (Show)


--------------------------------------------------------------------------------
-- Module hierarchy

type Hierarchy   = HashMap PackageName   PackageTree
type PackageTree = HashMap ComponentName FileTree
type FileTree    = HashMap ModuleName    Folder
type Files       = HashMap Element       (Set Dependency)

data Dependency
  = OtherPackage   PackageName
  | OtherComponent ComponentName
  | OtherModule    ModuleName
  deriving (Show, Eq, Ord)

data Folder = Folder Files FileTree
  deriving (Show)
