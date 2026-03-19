module Types where

import "this" Prelude

import System.FilePath


type Module = [Component]
type Component = String


moduleName :: FilePath -> Module
moduleName = splitDirectories . dropExtension
