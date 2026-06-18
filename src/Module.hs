module Module (extractImports) where

import "this" Prelude

import Data.List.Split            (splitOn)
import Data.Set                   as Set
import GHC.Data.EnumSet           as GHC
import GHC.Data.FastString        as GHC
import GHC.Data.StringBuffer      as GHC
import GHC.Hs.Extension           as GHC
import GHC.Parser                 as GHC
import GHC.Parser.Lexer           as GHC
import GHC.Types.PkgQual          as GHC
import GHC.Types.SourceText       as GHC
import GHC.Types.SrcLoc           as GHC
import GHC.Utils.Error            as GHC
import GHC.Utils.Outputable       as GHC
import Language.Haskell.Extension qualified as Cabal
import Language.Haskell.Syntax    as GHC
import Language.Haskell.TH.Syntax qualified as GHC

import Extensions
import Types


--------------------------------------------------------------------------------
-- API

extractImports
  :: MonadIO m
  => Set Cabal.KnownExtension
  -> FilePath
  -> m ModuleInfo
extractImports extensions path = do
  source <- liftIO $ readFile path
  let
    cabalExtensions = Set.fromList $ mapMaybe translateExtension $ Set.toList extensions
    fullExtensions = applyLocalExtensionModifiers source cabalExtensions
    parserState = mkInitialParserState fullExtensions path source
  pure $
    case unP parseHeader parserState of
      PFailed errorState -> do
        error $ show path ++ ": " ++ showPprUnsafe  (getPsErrorMessages errorState)
      POk _ hsModule ->
        ModuleInfo path do
          hsImport <- fmap (unXRec @GhcPs) $ hsmodImports $ unLoc hsModule
          let
            packageName =
              case ideclPkgQual hsImport of
                NoRawPkgQual  -> Unspecified
                RawPkgQual sl -> case unpackFS $ sl_fs sl of
                  "this" -> This
                  other  -> Other other
            moduleName = splitOn "." $ moduleNameString $ unXRec @GhcPs $ ideclName hsImport
          pure $ ImportInfo packageName moduleName


--------------------------------------------------------------------------------
-- Internal

mkInitialParserState
  :: Set GHC.Extension
  -> FilePath
  -> String
  -> PState
mkInitialParserState extensions filename source =
  initParserState options buffer location
  where
    buffer = stringToStringBuffer source
    location = mkRealSrcLoc (mkFastString filename) 1 1
    options = mkParserOpts exts diagnostics languages safeImports keepHaddock keepComments useLocationPragmas
    languages = []
    safeImports = False
    keepHaddock = False
    keepComments = False
    useLocationPragmas = False
    diagnostics = emptyDiagOpts
    exts = GHC.fromList $ Set.toList extensions
