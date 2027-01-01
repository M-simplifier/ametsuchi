module Main (main) where

import qualified TerrainTests
import qualified SeamTests
import qualified BotanyTests
import qualified MasonryTests
import qualified VolumeTests
import qualified TrailTests
import qualified PlacementTests
import qualified AuditTests
import qualified SpatialTests
import qualified GeometryTests
import qualified CompileTests
import qualified CodecTests
import qualified DesignTests
import qualified ExportTests
import qualified FieldTests
import qualified GeneratorTests
import qualified LandformTests
import qualified McpTests
import qualified ObserveTests
import qualified RouteTests
import qualified ToolsTests
import qualified ExperienceTests

main :: IO ()
main = mapM_ run
  [ ("TerrainTests", TerrainTests.tests)
  , ("SeamTests", SeamTests.tests)
  , ("BotanyTests", BotanyTests.tests)
  , ("MasonryTests", MasonryTests.tests)
  , ("VolumeTests", VolumeTests.tests)
  , ("TrailTests", TrailTests.tests)
  , ("PlacementTests", PlacementTests.tests)
  , ("AuditTests", AuditTests.tests)
  , ("SpatialTests", SpatialTests.tests)
  , ("GeometryTests", GeometryTests.tests)
  , ("CompileTests", CompileTests.tests)
  , ("CodecTests", CodecTests.tests)
  , ("DesignTests", DesignTests.tests)
  , ("ExportTests", ExportTests.tests)
  , ("FieldTests", FieldTests.tests)
  , ("GeneratorTests", GeneratorTests.tests)
  , ("LandformTests", LandformTests.tests)
  , ("McpTests", McpTests.tests)
  , ("ObserveTests", ObserveTests.tests)
  , ("RouteTests", RouteTests.tests)
  , ("ToolsTests", ToolsTests.tests)
  , ("ExperienceTests", ExperienceTests.tests)
  ]
  where run (name, action) = putStrLn name >> action
