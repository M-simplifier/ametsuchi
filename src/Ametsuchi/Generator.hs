-- | Expand procedural and primitive nodes into named geometry.
module Ametsuchi.Generator (expand) where

import qualified Ametsuchi.Generator.Architecture as Architecture
import qualified Ametsuchi.Generator.Bridge as Bridge
import Ametsuchi.Generator.Common
import qualified Ametsuchi.Generator.Landscape as Landscape
import Ametsuchi.Types

-- | The node's pose must already be in world coordinates. Compile a 'World'
-- to resolve parents and apply retouches to the resulting part IDs.
expand :: Int -> Node -> [Part]
expand worldSeed node = case form node of
  Group -> []
  LinkedBridge {} -> [] -- Compile resolves both anchors to a local Bridge.
  Primitive geometry -> [Part
    { partId = nodeId node
    , owner = nodeId node
    , pose = local node
    , shape = geometry
    , paint = colour node
    , purpose = usage node
    , labels = tags node
    }]
  House extent storeys
    | positiveSize extent && within 12 storeys -> Architecture.house site extent storeys
    | otherwise -> []
  Street count pitch
    | within 128 count && positive pitch -> Architecture.street site count pitch
    | otherwise -> []
  Grove width depth count
    | within 1024 count && positive width && positive depth -> Landscape.grove site width depth count
    | otherwise -> []
  Terrain extent divisions
    | positiveSize extent && within 64 divisions -> Landscape.terrain site extent divisions
    | otherwise -> []
  Bridge from to width -> Bridge.bridge site from to width
  where
    site = fromNode worldSeed node
    within limit count = count >= 1 && count <= limit
