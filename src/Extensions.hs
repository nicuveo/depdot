module Extensions
  ( applyLocalExtensionModifiers
  , translateExtension
  , defaultExtensionsFromLanguage
  ) where

import "this" Prelude

import Data.Either                (rights)
import Data.List                  qualified as List
import Data.Set                   as Set
import Language.Haskell.Extension qualified as Cabal
import Language.Haskell.TH.Syntax qualified as GHC
import Text.Parsec


--------------------------------------------------------------------------------
-- API

applyLocalExtensionModifiers
  :: String
  -> Set GHC.Extension
  -> Set GHC.Extension
applyLocalExtensionModifiers source extensions =
  List.foldl' applyExtension extensions
    $ rights
    $ List.map (parse extension "")
    $ lines source
  where
    extension = do
      spaces
      string "{-#"
      spaces
      string "LANGUAGE"
      spaces
      name <- many1 letter
      spaces
      string "#-}"
      spaces
      eof
      pure name

translateExtension :: Cabal.KnownExtension -> Maybe GHC.Extension
translateExtension = \case
  Cabal.AllowAmbiguousTypes               -> Just GHC.AllowAmbiguousTypes
  Cabal.AlternativeLayoutRule             -> Just GHC.AlternativeLayoutRule
  Cabal.AlternativeLayoutRuleTransitional -> Just GHC.AlternativeLayoutRuleTransitional
  Cabal.ApplicativeDo                     -> Just GHC.ApplicativeDo
  Cabal.Arrows                            -> Just GHC.Arrows
  Cabal.AutoDeriveTypeable                -> Just GHC.AutoDeriveTypeable
  Cabal.BangPatterns                      -> Just GHC.BangPatterns
  Cabal.BinaryLiterals                    -> Just GHC.BinaryLiterals
  Cabal.BlockArguments                    -> Just GHC.BlockArguments
  Cabal.CApiFFI                           -> Just GHC.CApiFFI
  Cabal.CPP                               -> Just GHC.Cpp
  Cabal.CUSKs                             -> Just GHC.CUSKs
  Cabal.ConstrainedClassMethods           -> Just GHC.ConstrainedClassMethods
  Cabal.ConstraintKinds                   -> Just GHC.ConstraintKinds
  Cabal.DataKinds                         -> Just GHC.DataKinds
  Cabal.DatatypeContexts                  -> Just GHC.DatatypeContexts
  Cabal.DeepSubsumption                   -> Just GHC.DeepSubsumption
  Cabal.DefaultSignatures                 -> Just GHC.DefaultSignatures
  Cabal.DeriveAnyClass                    -> Just GHC.DeriveAnyClass
  Cabal.DeriveDataTypeable                -> Just GHC.DeriveDataTypeable
  Cabal.DeriveFoldable                    -> Just GHC.DeriveFoldable
  Cabal.DeriveFunctor                     -> Just GHC.DeriveFunctor
  Cabal.DeriveGeneric                     -> Just GHC.DeriveGeneric
  Cabal.DeriveLift                        -> Just GHC.DeriveLift
  Cabal.DeriveTraversable                 -> Just GHC.DeriveTraversable
  Cabal.DerivingStrategies                -> Just GHC.DerivingStrategies
  Cabal.DerivingVia                       -> Just GHC.DerivingVia
  Cabal.DisambiguateRecordFields          -> Just GHC.DisambiguateRecordFields
  Cabal.DoAndIfThenElse                   -> Just GHC.DoAndIfThenElse
  Cabal.DoRec                             -> Nothing
  Cabal.DuplicateRecordFields             -> Just GHC.DuplicateRecordFields
  Cabal.EmptyCase                         -> Just GHC.EmptyCase
  Cabal.EmptyDataDecls                    -> Just GHC.EmptyDataDecls
  Cabal.EmptyDataDeriving                 -> Just GHC.EmptyDataDeriving
  Cabal.ExistentialQuantification         -> Just GHC.ExistentialQuantification
  Cabal.ExplicitForAll                    -> Just GHC.ExplicitForAll
  Cabal.ExplicitNamespaces                -> Just GHC.ExplicitNamespaces
  Cabal.ExtendedDefaultRules              -> Just GHC.ExtendedDefaultRules
  Cabal.ExtendedLiterals                  -> Just GHC.ExtendedLiterals
  Cabal.ExtensibleRecords                 -> Nothing
  Cabal.FieldSelectors                    -> Just GHC.FieldSelectors
  Cabal.FlexibleContexts                  -> Just GHC.FlexibleContexts
  Cabal.FlexibleInstances                 -> Just GHC.FlexibleInstances
  Cabal.ForeignFunctionInterface          -> Just GHC.ForeignFunctionInterface
  Cabal.FunctionalDependencies            -> Just GHC.FunctionalDependencies
  Cabal.GADTSyntax                        -> Just GHC.GADTSyntax
  Cabal.GADTs                             -> Just GHC.GADTs
  Cabal.GHCForeignImportPrim              -> Just GHC.GHCForeignImportPrim
  Cabal.GeneralisedNewtypeDeriving        -> Just GHC.GeneralizedNewtypeDeriving
  Cabal.GeneralizedNewtypeDeriving        -> Just GHC.GeneralizedNewtypeDeriving
  Cabal.Generics                          -> Nothing
  Cabal.HereDocuments                     -> Nothing
  Cabal.HexFloatLiterals                  -> Just GHC.HexFloatLiterals
  Cabal.ImplicitParams                    -> Just GHC.ImplicitParams
  Cabal.ImplicitPrelude                   -> Just GHC.ImplicitPrelude
  Cabal.ImportQualifiedPost               -> Just GHC.ImportQualifiedPost
  Cabal.ImpredicativeTypes                -> Just GHC.ImpredicativeTypes
  Cabal.IncoherentInstances               -> Just GHC.IncoherentInstances
  Cabal.InstanceSigs                      -> Just GHC.InstanceSigs
  Cabal.InterruptibleFFI                  -> Just GHC.InterruptibleFFI
  Cabal.JavaScriptFFI                     -> Just GHC.JavaScriptFFI
  Cabal.KindSignatures                    -> Just GHC.KindSignatures
  Cabal.LambdaCase                        -> Just GHC.LambdaCase
  Cabal.LexicalNegation                   -> Just GHC.LexicalNegation
  Cabal.LiberalTypeSynonyms               -> Just GHC.LiberalTypeSynonyms
  Cabal.LinearTypes                       -> Just GHC.LinearTypes
  Cabal.ListTuplePuns                     -> Just GHC.ListTuplePuns
  Cabal.MagicHash                         -> Just GHC.MagicHash
  Cabal.MonadComprehensions               -> Just GHC.MonadComprehensions
  Cabal.MonadFailDesugaring               -> Nothing
  Cabal.MonoLocalBinds                    -> Just GHC.MonoLocalBinds
  Cabal.MonoPatBinds                      -> Nothing
  Cabal.MonomorphismRestriction           -> Just GHC.MonomorphismRestriction
  Cabal.MultiParamTypeClasses             -> Just GHC.MultiParamTypeClasses
  Cabal.MultiWayIf                        -> Just GHC.MultiWayIf
  Cabal.MultilineStrings                  -> Nothing
  Cabal.NPlusKPatterns                    -> Just GHC.NPlusKPatterns
  Cabal.NamedDefaults                     -> Nothing
  Cabal.NamedFieldPuns                    -> Just GHC.NamedFieldPuns
  Cabal.NamedWildCards                    -> Just GHC.NamedWildCards
  Cabal.NegativeLiterals                  -> Just GHC.NegativeLiterals
  Cabal.NewQualifiedOperators             -> Nothing
  Cabal.NondecreasingIndentation          -> Just GHC.NondecreasingIndentation
  Cabal.NullaryTypeClasses                -> Just GHC.NullaryTypeClasses
  Cabal.NumDecimals                       -> Just GHC.NumDecimals
  Cabal.NumericUnderscores                -> Just GHC.NumericUnderscores
  Cabal.OrPatterns                        -> Nothing
  Cabal.OverlappingInstances              -> Just GHC.OverlappingInstances
  Cabal.OverloadedLabels                  -> Just GHC.OverloadedLabels
  Cabal.OverloadedLists                   -> Just GHC.OverloadedLists
  Cabal.OverloadedRecordDot               -> Just GHC.OverloadedRecordDot
  Cabal.OverloadedRecordUpdate            -> Just GHC.OverloadedRecordUpdate
  Cabal.OverloadedStrings                 -> Just GHC.OverloadedStrings
  Cabal.PackageImports                    -> Just GHC.PackageImports
  Cabal.ParallelArrays                    -> Just GHC.ParallelArrays
  Cabal.ParallelListComp                  -> Just GHC.ParallelListComp
  Cabal.PartialTypeSignatures             -> Just GHC.PartialTypeSignatures
  Cabal.PatternGuards                     -> Just GHC.PatternGuards
  Cabal.PatternSignatures                 -> Nothing
  Cabal.PatternSynonyms                   -> Just GHC.PatternSynonyms
  Cabal.PolyKinds                         -> Just GHC.PolyKinds
  Cabal.PolymorphicComponents             -> Nothing
  Cabal.PostfixOperators                  -> Just GHC.PostfixOperators
  Cabal.QualifiedDo                       -> Just GHC.QualifiedDo
  Cabal.QuantifiedConstraints             -> Just GHC.QuantifiedConstraints
  Cabal.QuasiQuotes                       -> Just GHC.QuasiQuotes
  Cabal.Rank2Types                        -> Nothing
  Cabal.RankNTypes                        -> Just GHC.RankNTypes
  Cabal.RebindableSyntax                  -> Just GHC.RebindableSyntax
  Cabal.RecordPuns                        -> Nothing
  Cabal.RecordWildCards                   -> Just GHC.RecordWildCards
  Cabal.RecursiveDo                       -> Just GHC.RecursiveDo
  Cabal.RegularPatterns                   -> Nothing
  Cabal.RelaxedLayout                     -> Just GHC.RelaxedLayout
  Cabal.RelaxedPolyRec                    -> Just GHC.RelaxedPolyRec
  Cabal.RequiredTypeArguments             -> Just GHC.RequiredTypeArguments
  Cabal.RestrictedTypeSynonyms            -> Nothing
  Cabal.RoleAnnotations                   -> Just GHC.RoleAnnotations
  Cabal.Safe                              -> Nothing
  Cabal.SafeImports                       -> Nothing
  Cabal.ScopedTypeVariables               -> Just GHC.ScopedTypeVariables
  Cabal.StandaloneDeriving                -> Just GHC.StandaloneDeriving
  Cabal.StandaloneKindSignatures          -> Just GHC.StandaloneKindSignatures
  Cabal.StarIsType                        -> Just GHC.StarIsType
  Cabal.StaticPointers                    -> Just GHC.StaticPointers
  Cabal.Strict                            -> Just GHC.Strict
  Cabal.StrictData                        -> Just GHC.StrictData
  Cabal.TemplateHaskell                   -> Just GHC.TemplateHaskell
  Cabal.TemplateHaskellQuotes             -> Just GHC.TemplateHaskellQuotes
  Cabal.TraditionalRecordSyntax           -> Just GHC.TraditionalRecordSyntax
  Cabal.TransformListComp                 -> Just GHC.TransformListComp
  Cabal.Trustworthy                       -> Nothing
  Cabal.TupleSections                     -> Just GHC.TupleSections
  Cabal.TypeAbstractions                  -> Just GHC.TypeAbstractions
  Cabal.TypeApplications                  -> Just GHC.TypeApplications
  Cabal.TypeData                          -> Just GHC.TypeData
  Cabal.TypeFamilies                      -> Just GHC.TypeFamilies
  Cabal.TypeFamilyDependencies            -> Just GHC.TypeFamilyDependencies
  Cabal.TypeInType                        -> Just GHC.TypeInType
  Cabal.TypeOperators                     -> Just GHC.TypeOperators
  Cabal.TypeSynonymInstances              -> Just GHC.TypeSynonymInstances
  Cabal.UnboxedSums                       -> Just GHC.UnboxedSums
  Cabal.UnboxedTuples                     -> Just GHC.UnboxedTuples
  Cabal.UndecidableInstances              -> Just GHC.UndecidableInstances
  Cabal.UndecidableSuperClasses           -> Just GHC.UndecidableSuperClasses
  Cabal.UnicodeSyntax                     -> Just GHC.UnicodeSyntax
  Cabal.UnliftedDatatypes                 -> Just GHC.UnliftedDatatypes
  Cabal.UnliftedFFITypes                  -> Just GHC.UnliftedFFITypes
  Cabal.UnliftedNewtypes                  -> Just GHC.UnliftedNewtypes
  Cabal.Unsafe                            -> Nothing
  Cabal.ViewPatterns                      -> Just GHC.ViewPatterns
  Cabal.XmlSyntax                         -> Nothing

defaultExtensionsFromLanguage :: Cabal.Language -> Set Cabal.KnownExtension
defaultExtensionsFromLanguage = Set.fromList . \case
  Cabal.Haskell98 ->
    [ Cabal.CUSKs
    , Cabal.DatatypeContexts
    , Cabal.DeepSubsumption
    , Cabal.FieldSelectors
    , Cabal.ImplicitPrelude
    , Cabal.MonomorphismRestriction
    , Cabal.NPlusKPatterns
    , Cabal.NondecreasingIndentation
    , Cabal.StarIsType
    , Cabal.TraditionalRecordSyntax
    ]
  Cabal.Haskell2010 ->
    [ Cabal.CUSKs
    , Cabal.DatatypeContexts
    , Cabal.DeepSubsumption
    , Cabal.DoAndIfThenElse
    , Cabal.EmptyDataDecls
    , Cabal.FieldSelectors
    , Cabal.ForeignFunctionInterface
    , Cabal.ImplicitPrelude
    , Cabal.MonomorphismRestriction
    , Cabal.PatternGuards
    , Cabal.RelaxedPolyRec
    , Cabal.StarIsType
    , Cabal.TraditionalRecordSyntax
    ]
  Cabal.GHC2021 ->
    [ Cabal.BangPatterns
    , Cabal.BinaryLiterals
    , Cabal.ConstrainedClassMethods
    , Cabal.ConstraintKinds
    , Cabal.DeriveDataTypeable
    , Cabal.DeriveFoldable
    , Cabal.DeriveFunctor
    , Cabal.DeriveGeneric
    , Cabal.DeriveLift
    , Cabal.DeriveTraversable
    , Cabal.DoAndIfThenElse
    , Cabal.EmptyCase
    , Cabal.EmptyDataDecls
    , Cabal.EmptyDataDeriving
    , Cabal.ExistentialQuantification
    , Cabal.ExplicitForAll
    , Cabal.FieldSelectors
    , Cabal.FlexibleContexts
    , Cabal.FlexibleInstances
    , Cabal.ForeignFunctionInterface
    , Cabal.GADTSyntax
    , Cabal.GeneralisedNewtypeDeriving
    , Cabal.HexFloatLiterals
    , Cabal.ImplicitPrelude
    , Cabal.ImportQualifiedPost
    , Cabal.InstanceSigs
    , Cabal.KindSignatures
    , Cabal.MonomorphismRestriction
    , Cabal.MultiParamTypeClasses
    , Cabal.NamedFieldPuns
    , Cabal.NamedWildCards
    , Cabal.NumericUnderscores
    , Cabal.PatternGuards
    , Cabal.PolyKinds
    , Cabal.PostfixOperators
    , Cabal.RankNTypes
    , Cabal.RelaxedPolyRec
    , Cabal.ScopedTypeVariables
    , Cabal.StandaloneDeriving
    , Cabal.StandaloneKindSignatures
    , Cabal.StarIsType
    , Cabal.TraditionalRecordSyntax
    , Cabal.TupleSections
    , Cabal.TypeApplications
    , Cabal.TypeOperators
    , Cabal.TypeSynonymInstances
    ]
  Cabal.GHC2024 ->
    [ Cabal.BangPatterns
    , Cabal.BinaryLiterals
    , Cabal.ConstrainedClassMethods
    , Cabal.ConstraintKinds
    , Cabal.DataKinds
    , Cabal.DeriveDataTypeable
    , Cabal.DeriveFoldable
    , Cabal.DeriveFunctor
    , Cabal.DeriveGeneric
    , Cabal.DeriveLift
    , Cabal.DeriveTraversable
    , Cabal.DerivingStrategies
    , Cabal.DisambiguateRecordFields
    , Cabal.DoAndIfThenElse
    , Cabal.EmptyCase
    , Cabal.EmptyDataDecls
    , Cabal.EmptyDataDeriving
    , Cabal.ExistentialQuantification
    , Cabal.ExplicitForAll
    , Cabal.ExplicitNamespaces
    , Cabal.FieldSelectors
    , Cabal.FlexibleContexts
    , Cabal.FlexibleInstances
    , Cabal.ForeignFunctionInterface
    , Cabal.GADTs
    , Cabal.GADTSyntax
    , Cabal.GeneralisedNewtypeDeriving
    , Cabal.HexFloatLiterals
    , Cabal.ImplicitPrelude
    , Cabal.ImportQualifiedPost
    , Cabal.InstanceSigs
    , Cabal.KindSignatures
    , Cabal.LambdaCase
    , Cabal.MonoLocalBinds
    , Cabal.MonomorphismRestriction
    , Cabal.MultiParamTypeClasses
    , Cabal.NamedFieldPuns
    , Cabal.NamedWildCards
    , Cabal.NumericUnderscores
    , Cabal.PatternGuards
    , Cabal.PolyKinds
    , Cabal.PostfixOperators
    , Cabal.RankNTypes
    , Cabal.RelaxedPolyRec
    , Cabal.RoleAnnotations
    , Cabal.ScopedTypeVariables
    , Cabal.StandaloneDeriving
    , Cabal.StandaloneKindSignatures
    , Cabal.StarIsType
    , Cabal.TraditionalRecordSyntax
    , Cabal.TupleSections
    , Cabal.TypeApplications
    , Cabal.TypeOperators
    , Cabal.TypeSynonymInstances
    ]
  _ -> []


--------------------------------------------------------------------------------
-- Internal

applyExtension
  :: Set GHC.Extension
  -> String
  -> Set GHC.Extension
applyExtension = flip \case
  "AllowAmbiguousTypes"                 -> Set.insert GHC.AllowAmbiguousTypes
  "AlternativeLayoutRule"               -> Set.insert GHC.AlternativeLayoutRule
  "AlternativeLayoutRuleTransitional"   -> Set.insert GHC.AlternativeLayoutRuleTransitional
  "ApplicativeDo"                       -> Set.insert GHC.ApplicativeDo
  "Arrows"                              -> Set.insert GHC.Arrows
  "AutoDeriveTypeable"                  -> Set.insert GHC.AutoDeriveTypeable
  "BangPatterns"                        -> Set.insert GHC.BangPatterns
  "BinaryLiterals"                      -> Set.insert GHC.BinaryLiterals
  "BlockArguments"                      -> Set.insert GHC.BlockArguments
  "CApiFFI"                             -> Set.insert GHC.CApiFFI
  "CUSKs"                               -> Set.insert GHC.CUSKs
  "ConstrainedClassMethods"             -> Set.insert GHC.ConstrainedClassMethods
  "ConstraintKinds"                     -> Set.insert GHC.ConstraintKinds
  "Cpp"                                 -> Set.insert GHC.Cpp
  "DataKinds"                           -> Set.insert GHC.DataKinds
  "DatatypeContexts"                    -> Set.insert GHC.DatatypeContexts
  "DeepSubsumption"                     -> Set.insert GHC.DeepSubsumption
  "DefaultSignatures"                   -> Set.insert GHC.DefaultSignatures
  "DeriveAnyClass"                      -> Set.insert GHC.DeriveAnyClass
  "DeriveDataTypeable"                  -> Set.insert GHC.DeriveDataTypeable
  "DeriveFoldable"                      -> Set.insert GHC.DeriveFoldable
  "DeriveFunctor"                       -> Set.insert GHC.DeriveFunctor
  "DeriveGeneric"                       -> Set.insert GHC.DeriveGeneric
  "DeriveLift"                          -> Set.insert GHC.DeriveLift
  "DeriveTraversable"                   -> Set.insert GHC.DeriveTraversable
  "DerivingStrategies"                  -> Set.insert GHC.DerivingStrategies
  "DerivingVia"                         -> Set.insert GHC.DerivingVia
  "DisambiguateRecordFields"            -> Set.insert GHC.DisambiguateRecordFields
  "DoAndIfThenElse"                     -> Set.insert GHC.DoAndIfThenElse
  "DuplicateRecordFields"               -> Set.insert GHC.DuplicateRecordFields
  "EmptyCase"                           -> Set.insert GHC.EmptyCase
  "EmptyDataDecls"                      -> Set.insert GHC.EmptyDataDecls
  "EmptyDataDeriving"                   -> Set.insert GHC.EmptyDataDeriving
  "ExistentialQuantification"           -> Set.insert GHC.ExistentialQuantification
  "ExplicitForAll"                      -> Set.insert GHC.ExplicitForAll
  "ExplicitNamespaces"                  -> Set.insert GHC.ExplicitNamespaces
  "ExtendedDefaultRules"                -> Set.insert GHC.ExtendedDefaultRules
  "ExtendedLiterals"                    -> Set.insert GHC.ExtendedLiterals
  "FieldSelectors"                      -> Set.insert GHC.FieldSelectors
  "FlexibleContexts"                    -> Set.insert GHC.FlexibleContexts
  "FlexibleInstances"                   -> Set.insert GHC.FlexibleInstances
  "ForeignFunctionInterface"            -> Set.insert GHC.ForeignFunctionInterface
  "FunctionalDependencies"              -> Set.insert GHC.FunctionalDependencies
  "GADTSyntax"                          -> Set.insert GHC.GADTSyntax
  "GADTs"                               -> Set.insert GHC.GADTs
  "GHCForeignImportPrim"                -> Set.insert GHC.GHCForeignImportPrim
  "GeneralizedNewtypeDeriving"          -> Set.insert GHC.GeneralizedNewtypeDeriving
  "HexFloatLiterals"                    -> Set.insert GHC.HexFloatLiterals
  "ImplicitParams"                      -> Set.insert GHC.ImplicitParams
  "ImplicitPrelude"                     -> Set.insert GHC.ImplicitPrelude
  "ImportQualifiedPost"                 -> Set.insert GHC.ImportQualifiedPost
  "ImpredicativeTypes"                  -> Set.insert GHC.ImpredicativeTypes
  "IncoherentInstances"                 -> Set.insert GHC.IncoherentInstances
  "InstanceSigs"                        -> Set.insert GHC.InstanceSigs
  "InterruptibleFFI"                    -> Set.insert GHC.InterruptibleFFI
  "JavaScriptFFI"                       -> Set.insert GHC.JavaScriptFFI
  "KindSignatures"                      -> Set.insert GHC.KindSignatures
  "LambdaCase"                          -> Set.insert GHC.LambdaCase
  "LexicalNegation"                     -> Set.insert GHC.LexicalNegation
  "LiberalTypeSynonyms"                 -> Set.insert GHC.LiberalTypeSynonyms
  "LinearTypes"                         -> Set.insert GHC.LinearTypes
  "ListTuplePuns"                       -> Set.insert GHC.ListTuplePuns
  "MagicHash"                           -> Set.insert GHC.MagicHash
  "MonadComprehensions"                 -> Set.insert GHC.MonadComprehensions
  "MonoLocalBinds"                      -> Set.insert GHC.MonoLocalBinds
  "MonomorphismRestriction"             -> Set.insert GHC.MonomorphismRestriction
  "MultiParamTypeClasses"               -> Set.insert GHC.MultiParamTypeClasses
  "MultiWayIf"                          -> Set.insert GHC.MultiWayIf
  "NPlusKPatterns"                      -> Set.insert GHC.NPlusKPatterns
  "NamedFieldPuns"                      -> Set.insert GHC.NamedFieldPuns
  "NamedWildCards"                      -> Set.insert GHC.NamedWildCards
  "NegativeLiterals"                    -> Set.insert GHC.NegativeLiterals
  "NondecreasingIndentation"            -> Set.insert GHC.NondecreasingIndentation
  "NullaryTypeClasses"                  -> Set.insert GHC.NullaryTypeClasses
  "NumDecimals"                         -> Set.insert GHC.NumDecimals
  "NumericUnderscores"                  -> Set.insert GHC.NumericUnderscores
  "OverlappingInstances"                -> Set.insert GHC.OverlappingInstances
  "OverloadedLabels"                    -> Set.insert GHC.OverloadedLabels
  "OverloadedLists"                     -> Set.insert GHC.OverloadedLists
  "OverloadedRecordDot"                 -> Set.insert GHC.OverloadedRecordDot
  "OverloadedRecordUpdate"              -> Set.insert GHC.OverloadedRecordUpdate
  "OverloadedStrings"                   -> Set.insert GHC.OverloadedStrings
  "PackageImports"                      -> Set.insert GHC.PackageImports
  "ParallelArrays"                      -> Set.insert GHC.ParallelArrays
  "ParallelListComp"                    -> Set.insert GHC.ParallelListComp
  "PartialTypeSignatures"               -> Set.insert GHC.PartialTypeSignatures
  "PatternGuards"                       -> Set.insert GHC.PatternGuards
  "PatternSynonyms"                     -> Set.insert GHC.PatternSynonyms
  "PolyKinds"                           -> Set.insert GHC.PolyKinds
  "PostfixOperators"                    -> Set.insert GHC.PostfixOperators
  "QualifiedDo"                         -> Set.insert GHC.QualifiedDo
  "QuantifiedConstraints"               -> Set.insert GHC.QuantifiedConstraints
  "QuasiQuotes"                         -> Set.insert GHC.QuasiQuotes
  "RankNTypes"                          -> Set.insert GHC.RankNTypes
  "RebindableSyntax"                    -> Set.insert GHC.RebindableSyntax
  "RecordWildCards"                     -> Set.insert GHC.RecordWildCards
  "RecursiveDo"                         -> Set.insert GHC.RecursiveDo
  "RelaxedLayout"                       -> Set.insert GHC.RelaxedLayout
  "RelaxedPolyRec"                      -> Set.insert GHC.RelaxedPolyRec
  "RequiredTypeArguments"               -> Set.insert GHC.RequiredTypeArguments
  "RoleAnnotations"                     -> Set.insert GHC.RoleAnnotations
  "ScopedTypeVariables"                 -> Set.insert GHC.ScopedTypeVariables
  "StandaloneDeriving"                  -> Set.insert GHC.StandaloneDeriving
  "StandaloneKindSignatures"            -> Set.insert GHC.StandaloneKindSignatures
  "StarIsType"                          -> Set.insert GHC.StarIsType
  "StaticPointers"                      -> Set.insert GHC.StaticPointers
  "Strict"                              -> Set.insert GHC.Strict
  "StrictData"                          -> Set.insert GHC.StrictData
  "TemplateHaskell"                     -> Set.insert GHC.TemplateHaskell
  "TemplateHaskellQuotes"               -> Set.insert GHC.TemplateHaskellQuotes
  "TraditionalRecordSyntax"             -> Set.insert GHC.TraditionalRecordSyntax
  "TransformListComp"                   -> Set.insert GHC.TransformListComp
  "TupleSections"                       -> Set.insert GHC.TupleSections
  "TypeAbstractions"                    -> Set.insert GHC.TypeAbstractions
  "TypeApplications"                    -> Set.insert GHC.TypeApplications
  "TypeData"                            -> Set.insert GHC.TypeData
  "TypeFamilies"                        -> Set.insert GHC.TypeFamilies
  "TypeFamilyDependencies"              -> Set.insert GHC.TypeFamilyDependencies
  "TypeInType"                          -> Set.insert GHC.TypeInType
  "TypeOperators"                       -> Set.insert GHC.TypeOperators
  "TypeSynonymInstances"                -> Set.insert GHC.TypeSynonymInstances
  "UnboxedSums"                         -> Set.insert GHC.UnboxedSums
  "UnboxedTuples"                       -> Set.insert GHC.UnboxedTuples
  "UndecidableInstances"                -> Set.insert GHC.UndecidableInstances
  "UndecidableSuperClasses"             -> Set.insert GHC.UndecidableSuperClasses
  "UnicodeSyntax"                       -> Set.insert GHC.UnicodeSyntax
  "UnliftedDatatypes"                   -> Set.insert GHC.UnliftedDatatypes
  "UnliftedFFITypes"                    -> Set.insert GHC.UnliftedFFITypes
  "UnliftedNewtypes"                    -> Set.insert GHC.UnliftedNewtypes
  "ViewPatterns"                        -> Set.insert GHC.ViewPatterns
  "NoAllowAmbiguousTypes"               -> Set.delete GHC.AllowAmbiguousTypes
  "NoAlternativeLayoutRule"             -> Set.delete GHC.AlternativeLayoutRule
  "NoAlternativeLayoutRuleTransitional" -> Set.delete GHC.AlternativeLayoutRuleTransitional
  "NoApplicativeDo"                     -> Set.delete GHC.ApplicativeDo
  "NoArrows"                            -> Set.delete GHC.Arrows
  "NoAutoDeriveTypeable"                -> Set.delete GHC.AutoDeriveTypeable
  "NoBangPatterns"                      -> Set.delete GHC.BangPatterns
  "NoBinaryLiterals"                    -> Set.delete GHC.BinaryLiterals
  "NoBlockArguments"                    -> Set.delete GHC.BlockArguments
  "NoCApiFFI"                           -> Set.delete GHC.CApiFFI
  "NoCUSKs"                             -> Set.delete GHC.CUSKs
  "NoConstrainedClassMethods"           -> Set.delete GHC.ConstrainedClassMethods
  "NoConstraintKinds"                   -> Set.delete GHC.ConstraintKinds
  "NoCpp"                               -> Set.delete GHC.Cpp
  "NoDataKinds"                         -> Set.delete GHC.DataKinds
  "NoDatatypeContexts"                  -> Set.delete GHC.DatatypeContexts
  "NoDeepSubsumption"                   -> Set.delete GHC.DeepSubsumption
  "NoDefaultSignatures"                 -> Set.delete GHC.DefaultSignatures
  "NoDeriveAnyClass"                    -> Set.delete GHC.DeriveAnyClass
  "NoDeriveDataTypeable"                -> Set.delete GHC.DeriveDataTypeable
  "NoDeriveFoldable"                    -> Set.delete GHC.DeriveFoldable
  "NoDeriveFunctor"                     -> Set.delete GHC.DeriveFunctor
  "NoDeriveGeneric"                     -> Set.delete GHC.DeriveGeneric
  "NoDeriveLift"                        -> Set.delete GHC.DeriveLift
  "NoDeriveTraversable"                 -> Set.delete GHC.DeriveTraversable
  "NoDerivingStrategies"                -> Set.delete GHC.DerivingStrategies
  "NoDerivingVia"                       -> Set.delete GHC.DerivingVia
  "NoDisambiguateRecordFields"          -> Set.delete GHC.DisambiguateRecordFields
  "NoDoAndIfThenElse"                   -> Set.delete GHC.DoAndIfThenElse
  "NoDuplicateRecordFields"             -> Set.delete GHC.DuplicateRecordFields
  "NoEmptyCase"                         -> Set.delete GHC.EmptyCase
  "NoEmptyDataDecls"                    -> Set.delete GHC.EmptyDataDecls
  "NoEmptyDataDeriving"                 -> Set.delete GHC.EmptyDataDeriving
  "NoExistentialQuantification"         -> Set.delete GHC.ExistentialQuantification
  "NoExplicitForAll"                    -> Set.delete GHC.ExplicitForAll
  "NoExplicitNamespaces"                -> Set.delete GHC.ExplicitNamespaces
  "NoExtendedDefaultRules"              -> Set.delete GHC.ExtendedDefaultRules
  "NoExtendedLiterals"                  -> Set.delete GHC.ExtendedLiterals
  "NoFieldSelectors"                    -> Set.delete GHC.FieldSelectors
  "NoFlexibleContexts"                  -> Set.delete GHC.FlexibleContexts
  "NoFlexibleInstances"                 -> Set.delete GHC.FlexibleInstances
  "NoForeignFunctionInterface"          -> Set.delete GHC.ForeignFunctionInterface
  "NoFunctionalDependencies"            -> Set.delete GHC.FunctionalDependencies
  "NoGADTSyntax"                        -> Set.delete GHC.GADTSyntax
  "NoGADTs"                             -> Set.delete GHC.GADTs
  "NoGHCForeignImportPrim"              -> Set.delete GHC.GHCForeignImportPrim
  "NoGeneralizedNewtypeDeriving"        -> Set.delete GHC.GeneralizedNewtypeDeriving
  "NoHexFloatLiterals"                  -> Set.delete GHC.HexFloatLiterals
  "NoImplicitParams"                    -> Set.delete GHC.ImplicitParams
  "NoImplicitPrelude"                   -> Set.delete GHC.ImplicitPrelude
  "NoImportQualifiedPost"               -> Set.delete GHC.ImportQualifiedPost
  "NoImpredicativeTypes"                -> Set.delete GHC.ImpredicativeTypes
  "NoIncoherentInstances"               -> Set.delete GHC.IncoherentInstances
  "NoInstanceSigs"                      -> Set.delete GHC.InstanceSigs
  "NoInterruptibleFFI"                  -> Set.delete GHC.InterruptibleFFI
  "NoJavaScriptFFI"                     -> Set.delete GHC.JavaScriptFFI
  "NoKindSignatures"                    -> Set.delete GHC.KindSignatures
  "NoLambdaCase"                        -> Set.delete GHC.LambdaCase
  "NoLexicalNegation"                   -> Set.delete GHC.LexicalNegation
  "NoLiberalTypeSynonyms"               -> Set.delete GHC.LiberalTypeSynonyms
  "NoLinearTypes"                       -> Set.delete GHC.LinearTypes
  "NoListTuplePuns"                     -> Set.delete GHC.ListTuplePuns
  "NoMagicHash"                         -> Set.delete GHC.MagicHash
  "NoMonadComprehensions"               -> Set.delete GHC.MonadComprehensions
  "NoMonoLocalBinds"                    -> Set.delete GHC.MonoLocalBinds
  "NoMonomorphismRestriction"           -> Set.delete GHC.MonomorphismRestriction
  "NoMultiParamTypeClasses"             -> Set.delete GHC.MultiParamTypeClasses
  "NoMultiWayIf"                        -> Set.delete GHC.MultiWayIf
  "NoNPlusKPatterns"                    -> Set.delete GHC.NPlusKPatterns
  "NoNamedFieldPuns"                    -> Set.delete GHC.NamedFieldPuns
  "NoNamedWildCards"                    -> Set.delete GHC.NamedWildCards
  "NoNegativeLiterals"                  -> Set.delete GHC.NegativeLiterals
  "NoNondecreasingIndentation"          -> Set.delete GHC.NondecreasingIndentation
  "NoNullaryTypeClasses"                -> Set.delete GHC.NullaryTypeClasses
  "NoNumDecimals"                       -> Set.delete GHC.NumDecimals
  "NoNumericUnderscores"                -> Set.delete GHC.NumericUnderscores
  "NoOverlappingInstances"              -> Set.delete GHC.OverlappingInstances
  "NoOverloadedLabels"                  -> Set.delete GHC.OverloadedLabels
  "NoOverloadedLists"                   -> Set.delete GHC.OverloadedLists
  "NoOverloadedRecordDot"               -> Set.delete GHC.OverloadedRecordDot
  "NoOverloadedRecordUpdate"            -> Set.delete GHC.OverloadedRecordUpdate
  "NoOverloadedStrings"                 -> Set.delete GHC.OverloadedStrings
  "NoPackageImports"                    -> Set.delete GHC.PackageImports
  "NoParallelArrays"                    -> Set.delete GHC.ParallelArrays
  "NoParallelListComp"                  -> Set.delete GHC.ParallelListComp
  "NoPartialTypeSignatures"             -> Set.delete GHC.PartialTypeSignatures
  "NoPatternGuards"                     -> Set.delete GHC.PatternGuards
  "NoPatternSynonyms"                   -> Set.delete GHC.PatternSynonyms
  "NoPolyKinds"                         -> Set.delete GHC.PolyKinds
  "NoPostfixOperators"                  -> Set.delete GHC.PostfixOperators
  "NoQualifiedDo"                       -> Set.delete GHC.QualifiedDo
  "NoQuantifiedConstraints"             -> Set.delete GHC.QuantifiedConstraints
  "NoQuasiQuotes"                       -> Set.delete GHC.QuasiQuotes
  "NoRankNTypes"                        -> Set.delete GHC.RankNTypes
  "NoRebindableSyntax"                  -> Set.delete GHC.RebindableSyntax
  "NoRecordWildCards"                   -> Set.delete GHC.RecordWildCards
  "NoRecursiveDo"                       -> Set.delete GHC.RecursiveDo
  "NoRelaxedLayout"                     -> Set.delete GHC.RelaxedLayout
  "NoRelaxedPolyRec"                    -> Set.delete GHC.RelaxedPolyRec
  "NoRequiredTypeArguments"             -> Set.delete GHC.RequiredTypeArguments
  "NoRoleAnnotations"                   -> Set.delete GHC.RoleAnnotations
  "NoScopedTypeVariables"               -> Set.delete GHC.ScopedTypeVariables
  "NoStandaloneDeriving"                -> Set.delete GHC.StandaloneDeriving
  "NoStandaloneKindSignatures"          -> Set.delete GHC.StandaloneKindSignatures
  "NoStarIsType"                        -> Set.delete GHC.StarIsType
  "NoStaticPointers"                    -> Set.delete GHC.StaticPointers
  "NoStrict"                            -> Set.delete GHC.Strict
  "NoStrictData"                        -> Set.delete GHC.StrictData
  "NoTemplateHaskell"                   -> Set.delete GHC.TemplateHaskell
  "NoTemplateHaskellQuotes"             -> Set.delete GHC.TemplateHaskellQuotes
  "NoTraditionalRecordSyntax"           -> Set.delete GHC.TraditionalRecordSyntax
  "NoTransformListComp"                 -> Set.delete GHC.TransformListComp
  "NoTupleSections"                     -> Set.delete GHC.TupleSections
  "NoTypeAbstractions"                  -> Set.delete GHC.TypeAbstractions
  "NoTypeApplications"                  -> Set.delete GHC.TypeApplications
  "NoTypeData"                          -> Set.delete GHC.TypeData
  "NoTypeFamilies"                      -> Set.delete GHC.TypeFamilies
  "NoTypeFamilyDependencies"            -> Set.delete GHC.TypeFamilyDependencies
  "NoTypeInType"                        -> Set.delete GHC.TypeInType
  "NoTypeOperators"                     -> Set.delete GHC.TypeOperators
  "NoTypeSynonymInstances"              -> Set.delete GHC.TypeSynonymInstances
  "NoUnboxedSums"                       -> Set.delete GHC.UnboxedSums
  "NoUnboxedTuples"                     -> Set.delete GHC.UnboxedTuples
  "NoUndecidableInstances"              -> Set.delete GHC.UndecidableInstances
  "NoUndecidableSuperClasses"           -> Set.delete GHC.UndecidableSuperClasses
  "NoUnicodeSyntax"                     -> Set.delete GHC.UnicodeSyntax
  "NoUnliftedDatatypes"                 -> Set.delete GHC.UnliftedDatatypes
  "NoUnliftedFFITypes"                  -> Set.delete GHC.UnliftedFFITypes
  "NoUnliftedNewtypes"                  -> Set.delete GHC.UnliftedNewtypes
  "NoViewPatterns"                      -> Set.delete GHC.ViewPatterns
  _                                     -> id
