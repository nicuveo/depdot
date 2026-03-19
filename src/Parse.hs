module Parse (parseImports) where

import "this" Prelude

import Data.List.Split         (splitOn)
import GHC.Data.EnumSet        as GHC
import GHC.Data.FastString     as GHC
import GHC.Data.StringBuffer   as GHC
import GHC.Hs.Extension        as GHC
import GHC.Parser              as GHC
import GHC.Parser.Lexer        as GHC
import GHC.Types.PkgQual       as GHC
import GHC.Types.SourceText    as GHC
import GHC.Types.SrcLoc        as GHC
import GHC.Utils.Error         as GHC
import GHC.Utils.Outputable    as GHC
import Language.Haskell.Syntax as GHC

import Types


parseImports :: MonadIO m => FilePath -> m [Module]
parseImports filename = do
  source <- liftIO $ readFile filename
  let parserState = mkInitialParserState filename source
  case unP parseHeader parserState of
    PFailed errorState -> do
      error $ show filename ++ ": " ++ showPprUnsafe  (getPsErrorMessages errorState)
    POk _ hsModule -> pure do
      hsImport <- map (unXRec @GhcPs) $ hsmodImports $ unLoc hsModule
      case ideclPkgQual hsImport of
        NoRawPkgQual ->
          pass
        RawPkgQual stringLiteral ->
          guard $ sl_fs stringLiteral == "this"
      pure $ splitOn "." $ moduleNameString $ unXRec @GhcPs $ ideclName hsImport

mkInitialParserState :: FilePath -> String -> PState
mkInitialParserState filename source = initParserState options buffer location
  where
    buffer = stringToStringBuffer source
    location = mkRealSrcLoc (mkFastString filename) 1 1
    options = mkParserOpts extensions diagnostics languages safeImports keepHaddock keepComments useLocationPragmas
    languages = []
    safeImports = False
    keepHaddock = False
    keepComments = False
    useLocationPragmas = False
    diagnostics = emptyDiagOpts
    extensions = fromList [minBound .. maxBound]
