module Graph
  ( renderFolders
  , renderModules
  ) where

import "this" Prelude      hiding (mod)

import Data.HashMap.Strict qualified as M
import Data.List.Extra     qualified as L
import Data.Set            (Set)
import Data.Set            qualified as S
import Data.Text           qualified as T
import Text.Dot
import TextBuilder         qualified as TB

import Hierarchy
import Types


renderFolders :: Hierarchy -> HashMap Module [Module] -> Text
renderFolders hierarchy edges = TB.toText $ strictDigraph do
  initializeGraph
  let edgeSet = edges
        & M.toList
        & concatMap mkEdges
        & S.fromList
      known = knownNodes edgeSet
  renderEdgeSet edgeSet
  renderHierarchy known [] hierarchy
  where
    renderHierarchy known path h =
      for_ (M.toList h) \(name, Folder _ h') -> do
        let path' = path ++ name
        when (any (hasCommonPrefix path') known) do
          let known' = S.delete path' known
          if | not $ any (hasCommonPrefix path') known' -> do
                 folderID <- node $ display name
                 attributes folderID <>:= folderAttributes
                 registerItAs $ display path'
             | null name -> do
                 renderHierarchy known' path' h'
             | otherwise -> cluster do
                 folderID <- itsID
                 its label ?= display name
                 attributes folderID <>:= folderAttributes
                 registerItAs $ display path'
                 renderHierarchy known' path' h'
    mkEdges (mod, deps) = do
      dep <- deps
      guard $ not $ hasCommonPrefix (init mod) (init dep)
      pure $ findHighestEdge mod dep

renderModules :: Hierarchy -> HashMap Module [Module] -> Text
renderModules hierarchy edges = TB.toText $ strictDigraph do
  initializeGraph
  let edgeSet = edges
        & M.toList
        & concatMap mkEdges
        & S.fromList
      known = knownNodes edgeSet
  renderEdgeSet edgeSet
  renderHierarchy known [] hierarchy
  where
    renderHierarchy known path h =
      for_ (M.toList h) \(name, Folder fs h') -> do
        let path' = path ++ name
        when (any (hasCommonPrefix path') known) do
          let known' = S.delete path' known
          if | not $ any (hasCommonPrefix path') known' -> do
                 folderID <- node $ display name
                 attributes folderID <>:= folderAttributes
                 registerItAs $ display path'
             | null name -> do
                 visitFiles known fs
                 renderHierarchy known' path' h'
             | otherwise -> cluster do
                 folderID <- itsID
                 its label ?= display name
                 attributes folderID <>:= folderAttributes
                 registerItAs $ display path'
                 visitFiles known fs
                 renderHierarchy known' path' h'
    visitFiles known fs = do
      for_ (M.toList fs) \(mname, File mod _) -> do
        when (labelAsModule mod `S.member` known) do
          moduleID <- node $ T.pack mname
          attributes moduleID <>:= moduleAttributes
          registerItAs $ display $ labelAsModule mod
    mkEdges (labelAsModule -> mod, map labelAsModule -> deps) = do
      dep <- deps
      if | init mod ==             init dep -> []
         | init mod `L.isPrefixOf` init dep -> []
         | otherwise                        -> pure $ findHighestEdge mod dep


--------------------------------------------------------------------------------
-- attributes

nodeDefaults, edgeDefaults, clusterDefaults :: Attributes
nodeDefaults = M.fromList
  [ ("fontsize", "16")
  , ("fontname", "Helvetica")
  ]
edgeDefaults = M.fromList
  [ ("fontsize", "16")
  , ("fontname", "Helvetica")
  ]
clusterDefaults = M.fromList
  [ ("labeljust", "l")
  , ("fontsize",  "16")
  , ("fontname",  "Helvetica")
  , ("margin",    "20")
  ]

graphAttributes :: Attributes
graphAttributes = M.fromList
  [ ("ranksep", "1.8 equally")
  , ("nodesep", "1.8")
  ]

moduleAttributes :: Attributes
moduleAttributes = M.fromList
  [
  ]

folderAttributes :: Attributes
folderAttributes = M.fromList
  [ ("shape", "rectangle")
  ]

bidirectionalEdgeAttributes :: Attributes
bidirectionalEdgeAttributes = M.fromList
  [ ("dir",      "both")
  , ("color",    "#BB0000")
  , ("penwidth", "3")
  ]

upwardsEdgeAttributes :: Attributes
upwardsEdgeAttributes = M.fromList
  [ ("color",    "#BB00DD")
  , ("penwidth", "2")
  ]


--------------------------------------------------------------------------------
-- internal helpers

initializeGraph :: Dot ()
initializeGraph = do
  defaults Node .= nodeDefaults
  defaults Edge .= edgeDefaults
  defaults Cluster .= clusterDefaults
  attributes rootGraph <>:= graphAttributes

knownNodes :: Set (Module, Module) -> Set Module
knownNodes = S.fromList . concatMap (\p -> [fst p, snd p]) . S.toList

labelAsModule :: [Component] -> [Component]
labelAsModule path =
  let (f, m) = splitAt (length path - 1) path
  in  f <> map ("@" <>) m


renderEdgeSet :: Set (Module, Module) -> Dot ()
renderEdgeSet = go
  where
    go edgeSet
      | S.null edgeSet = pass
      | ((edgeFrom, edgeTo), edgeSet') <- S.deleteFindMin edgeSet = do
          edgeId <- retrieve (display edgeFrom) --> retrieve (display edgeTo)
          if | (edgeTo, edgeFrom) `S.member` edgeSet' -> do
                 attributes edgeId <>:= bidirectionalEdgeAttributes
                 go $ S.delete (edgeTo, edgeFrom) edgeSet'
             | elem '@' (concat edgeTo) -> do
                 attributes edgeId <>:= upwardsEdgeAttributes
                 go edgeSet'
             | otherwise -> do
                 go edgeSet'


findHighestEdge :: [Component] -> [Component] -> ([Component], [Component])
findHighestEdge lm rm = go $ zip lm rm
  where
    go ((l,r):s)
      | l == r    = let (l', r') = go s in (l:l', r:r')
      | otherwise = (pure l, pure r)
    go _ = error $ "invalid edge: " ++ show (lm, rm)

hasCommonPrefix :: Eq a => [a] -> [a] -> Bool
hasCommonPrefix = and ... zipWith (==)

display :: Module -> Text
display = T.pack . L.intercalate "."
