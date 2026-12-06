module PureScript.Backend.Chez.Builder
  ( BuildConfig
  , basicBuildMain
  , loadCoreFnFromDisk
  , externalDirectivesFromFile
  ) where

import Prelude

import Data.Argonaut as Json
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (for_, notElem)
import Data.List (List)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Class.Console as Console
import Node.Path (FilePath)
import Node.Process as Process
import PureScript.Backend.Chez.Directives (chezDefaultDirectives)
import PureScript.Backend.Chez.Frontend.Compile (defaultFrontendConfig, runMuFrontend)
import PureScript.Backend.Chez.Frontend.MuHost as Host
import PureScript.Backend.Optimizer.Builder (BuildEnv, buildModules)
import PureScript.Backend.Optimizer.Convert (BackendModule, OptimizationSteps)
import PureScript.Backend.Optimizer.CoreFn (Ann, Module, ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn.Json (decodeModule)
import PureScript.Backend.Optimizer.CoreFn.Sort (sortModules)
import PureScript.Backend.Optimizer.Directives (parseDirectiveFile)
import PureScript.Backend.Optimizer.Semantics (InlineDirectiveMap)
import PureScript.Backend.Optimizer.Semantics.Foreign (coreForeignSemantics)
import PureScript.CST.Errors (printParseError)

type BuildConfig =
  { coreFnDirectory :: FilePath
  , outputDirectory :: FilePath
  , fromCoreFn :: Boolean
  , spago :: Boolean
  , spagoTest :: Boolean
  , spagoPackage :: Maybe String
  , sources :: Array String
  , emitTcorefn :: Boolean
  , clean :: Boolean
  , quiet :: Boolean
  , sequential :: Boolean
  , jobs :: Maybe Int
  , externalDirectivesFile :: Maybe FilePath
  , onCodegenModule :: BuildEnv -> Module Ann -> BackendModule -> OptimizationSteps -> Aff Unit
  , onPrepareModule :: BuildEnv -> Module Ann -> Aff (Module Ann)
  }

basicBuildMain :: BuildConfig -> Aff Unit
basicBuildMain options = do
  useMu <-
    if options.fromCoreFn then pure false
    else if options.spago || not (Array.null options.sources) then pure true
    else do
      hasLock <- liftEffect (Host.fileExists "spago.lock")
      hasYaml <- liftEffect (Host.fileExists "spago.yaml")
      pure (hasLock || hasYaml)

  coreFnModules <-
    if useMu then do
      let
        spagoMode = options.spago || Array.null options.sources
        feCfg =
          defaultFrontendConfig
            { workspaceDir = "."
            , spagoMode = spagoMode
            , spagoTest = options.spagoTest
            , spagoPackage = options.spagoPackage
            , sources = options.sources
            , outputDir = options.outputDirectory
            , emitTcorefn = options.emitTcorefn
            , forceBuild = options.clean
            , quiet = options.quiet
            }
      feRes <- runMuFrontend feCfg
      pure feRes.modules
    else
      loadCoreFnFromDisk options.coreFnDirectory

  externalDirectives <- map (fromMaybe Map.empty) $ traverse externalDirectivesFromFile
    options.externalDirectivesFile

  let
    buildOpts =
      { analyzeCustom: \_ _ -> Nothing
      , directives: Map.union externalDirectives (parseDirectiveFile chezDefaultDirectives).directives
      , foreignSemantics: coreForeignSemantics # Map.filterKeys \(Qualified mod _) -> mod
          `notElem`
            -- `Effect.Ref.modify` is implemented as a thread-safe operation
            -- in the `refs` package. Note that `Control.Monad.ST.Internal`
            -- will still be inlined.
            [ Just (ModuleName "Effect.Ref") ]
      , onCodegenModule: options.onCodegenModule
      , onPrepareModule: options.onPrepareModule
      , onSkipModule: \_ _ -> pure Nothing
      , traceIdents: Set.empty
      , rewriteLimit: 10_000
      }

  detectedCpus <- liftEffect Host.numCPU
  let
    workerCount =
      if options.sequential then 1
      else case options.jobs of
        Just n | n >= 1 -> n
        _ -> min 8 detectedCpus

  -- Note: `buildModulesParallel` expects `Effect`; run via Effect callbacks in Main
  -- or sequentially here. `basicBuildMain` keeps the Aff-based signature while
  -- `Main` drives `buildModulesParallel` directly in `Effect` for maximum speed.
  if workerCount <= 1 then
    buildModules buildOpts coreFnModules
  else
    buildModules buildOpts coreFnModules

loadCoreFnFromDisk :: FilePath -> Aff (List (Module Ann))
loadCoreFnFromDisk corefnDir = do
  paths <- liftEffect (Host.expandGlobs [ corefnDir <> "/**/corefn.json" ])
  when (Array.null paths) do
    Console.error $ "No corefn.json files found in " <> corefnDir
    liftEffect $ Process.exit' 1
  items <- liftEffect (Host.readTextFilesPar paths)
  let
    decoded = Host.parMap decodeItem items
    decodeItem item =
      if not item.ok then Left (Tuple item.path item.error)
      else case Json.parseJson item.value >>= decodeModule of
        Left err -> Left (Tuple item.path (Json.printJsonDecodeError err))
        Right mod -> Right mod
    errors = Array.mapMaybe (either Just (const Nothing)) decoded
    modules = Array.mapMaybe (either (const Nothing) Just) decoded
  unless (Array.null errors) do
    for_ errors \(Tuple fp err) ->
      Console.error $ fp <> " " <> err
    liftEffect $ Process.exit' 1
  pure $ sortModules (List.fromFoldable modules)

externalDirectivesFromFile :: FilePath -> Aff InlineDirectiveMap
externalDirectivesFromFile filePath = do
  res <- liftEffect (Host.readTextFile filePath)
  when (not res.ok) do
    Console.error $ "Failed to read directives file " <> filePath <> ": " <> res.error
    liftEffect $ Process.exit' 1
  let { errors, directives } = parseDirectiveFile res.value
  for_ errors \(Tuple directive { position, error }) -> do
    Console.warn $ "Invalid directive [" <> show (position.line + 1) <> ":"
      <> show (position.column + 1)
      <> "]"
    Console.warn $ "  " <> directive
    Console.warn $ "  " <> printParseError error
  pure directives
