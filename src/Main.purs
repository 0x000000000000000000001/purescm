module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (notElem, traverse_)
import Data.Int as Int
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Monoid (power)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Dodo as Dodo
import Effect (Effect)
import Effect.Aff (Aff, launchAff_, runAff_, throwError)
import Effect.Aff as Aff
import Effect.Class (liftEffect)
import Effect.Class.Console as Console
import Effect.Exception (message)
import Effect.Ref as Ref
import Node.Path (FilePath)
import Node.Path as Path
import Node.Process as Process
import PureScript.Backend.Chez.Builder (externalDirectivesFromFile, loadCoreFnFromDisk)
import PureScript.Backend.Chez.Constants (moduleForeign, moduleLib, schemeExt)
import PureScript.Backend.Chez.Convert (codegenModule)
import PureScript.Backend.Chez.Directives (chezDefaultDirectives)
import PureScript.Backend.Chez.Frontend.Compile (defaultFrontendConfig, runMuFrontend)
import PureScript.Backend.Chez.Frontend.MuHost as Host
import PureScript.Backend.Chez.Printer as Printer
import PureScript.Backend.Optimizer.Builder (buildModules, buildModulesParallel)
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Module(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Directives (parseDirectiveFile)
import PureScript.Backend.Optimizer.Semantics.Foreign (coreForeignSemantics)

purescmVersion :: String
purescmVersion = "1.12.0"

type BuildArgs =
  { coreFnDir :: FilePath
  , outputDir :: FilePath
  , directivesFile :: Maybe FilePath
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
  , cwd :: Maybe String
  }

type BundleArgs =
  { moduleName :: String
  , libDir :: FilePath
  , outputDir :: FilePath
  }

type RunArgs =
  { moduleName :: String
  , libDir :: FilePath
  }

data Command
  = Build BuildArgs
  | Bundle BundleArgs
  | Run RunArgs
  | ShowHelp String
  | ShowVersion

defaultBuildArgs :: BuildArgs
defaultBuildArgs =
  { coreFnDir: Path.concat [ ".", "output" ]
  , outputDir: Path.concat [ ".", "output" ]
  , directivesFile: Nothing
  , fromCoreFn: false
  , spago: false
  , spagoTest: false
  , spagoPackage: Nothing
  , sources: []
  , emitTcorefn: false
  , clean: false
  , quiet: false
  , sequential: false
  , jobs: Nothing
  , cwd: Nothing
  }

defaultBundleArgs :: BundleArgs
defaultBundleArgs =
  { moduleName: "Main"
  , libDir: Path.concat [ ".", "output" ]
  , outputDir: Path.concat [ ".", "output" ]
  }

defaultRunArgs :: RunArgs
defaultRunArgs =
  { moduleName: "Main"
  , libDir: Path.concat [ ".", "output" ]
  }

topHelpText :: String
topHelpText = String.joinWith "\n"
  [ "purescm - Chez Scheme backend for PureScript (autonomous mu + PBO)"
  , ""
  , "Usage: purescm <command> [options]"
  , ""
  , "Commands:"
  , "  build        Build Chez Scheme code (autonomous via embedded mu + PBO, or --from-corefn)"
  , "  bundle-app   Bundle compiled Scheme files into a single Chez program"
  , "  run          Run a compiled Scheme program using Chez Scheme"
  , ""
  , "Options:"
  , "  -v, --version   Show the current version of purescm"
  , "  -h, --help      Show this help message"
  ]

buildHelpText :: String
buildHelpText = String.joinWith "\n"
  [ "Usage: purescm build [options]"
  , ""
  , "Options:"
  , "  --from-corefn          Read prebuilt corefn.json files from --corefn-dir instead of running embedded mu"
  , "  --corefn-dir <dir>     Input directory containing corefn.json files (default: ./output)"
  , "  -o, --output <dir>     Output directory for generated Scheme files (default: ./output)"
  , "  --directives <file>    External inline directives file"
  , "  --spago                Discover sources from spago.lock / spago.yaml via embedded mu"
  , "  --spago-test           Include test sources when discovering a Spago project"
  , "  -p, --package <name>   Select a workspace package from spago.lock"
  , "  -s, --sources <glob>   PureScript source file globs (repeatable)"
  , "  --emit-tcorefn         Also emit corefn.json files when running embedded mu"
  , "  -C, --clean            Force a full rebuild ignoring cached mu interfaces"
  , "  -q, --quiet            Suppress per-module progress output"
  , "  --sequential           Disable parallel PBO optimization and Chez codegen workers"
  , "  -j, --jobs <n>         Number of parallel PBO workers (default: min(8, numCPU))"
  , "  --cwd <dir>            Set working directory before building"
  , "  -h, --help             Show this help message"
  ]

bundleHelpText :: String
bundleHelpText = String.joinWith "\n"
  [ "Usage: purescm bundle-app [options]"
  , ""
  , "Options:"
  , "  --main <module>        Entry point module (default: Main)"
  , "  --libdir <dir>         Path to compiled Scheme files (default: ./output)"
  , "  --output <dir>         Output directory for bundled program (default: ./output)"
  , "  -h, --help             Show this help message"
  ]

runHelpText :: String
runHelpText = String.joinWith "\n"
  [ "Usage: purescm run [options]"
  , ""
  , "Options:"
  , "  --main <module>        Entry point module (default: Main)"
  , "  --libdir <dir>         Path to compiled Scheme files (default: ./output)"
  , "  -h, --help             Show this help message"
  ]

parseCliArgs :: Array String -> Either String Command
parseCliArgs args = case Array.uncons args of
  Nothing -> Right (ShowHelp topHelpText)
  Just { head, tail } -> case head of
    "-h" -> Right (ShowHelp topHelpText)
    "--help" -> Right (ShowHelp topHelpText)
    "-v" -> Right ShowVersion
    "--version" -> Right ShowVersion
    "build" -> parseBuildArgs defaultBuildArgs tail
    "bundle-app" -> parseBundleArgs defaultBundleArgs tail
    "run" -> parseRunArgs defaultRunArgs tail
    other -> Left ("Unknown command: " <> other <> "\n\n" <> topHelpText)

parseBuildArgs :: BuildArgs -> Array String -> Either String Command
parseBuildArgs acc args = case Array.uncons args of
  Nothing -> Right (Build acc)
  Just { head, tail } -> case head of
    "-h" -> Right (ShowHelp buildHelpText)
    "--help" -> Right (ShowHelp buildHelpText)
    "--from-corefn" -> parseBuildArgs (acc { fromCoreFn = true }) tail
    "--spago" -> parseBuildArgs (acc { spago = true }) tail
    "--spago-test" -> parseBuildArgs (acc { spagoTest = true }) tail
    "--emit-tcorefn" -> parseBuildArgs (acc { emitTcorefn = true }) tail
    "-C" -> parseBuildArgs (acc { clean = true }) tail
    "--clean" -> parseBuildArgs (acc { clean = true }) tail
    "-q" -> parseBuildArgs (acc { quiet = true }) tail
    "--quiet" -> parseBuildArgs (acc { quiet = true }) tail
    "--sequential" -> parseBuildArgs (acc { sequential = true }) tail
    "--corefn-dir" -> needVal head tail \v rest -> parseBuildArgs (acc { coreFnDir = v }) rest
    "-o" -> needVal head tail \v rest -> parseBuildArgs (acc { outputDir = v }) rest
    "--output" -> needVal head tail \v rest -> parseBuildArgs (acc { outputDir = v }) rest
    "--directives" -> needVal head tail \v rest -> parseBuildArgs (acc { directivesFile = Just v }) rest
    "-p" -> needVal head tail \v rest -> parseBuildArgs (acc { spagoPackage = Just v }) rest
    "--package" -> needVal head tail \v rest -> parseBuildArgs (acc { spagoPackage = Just v }) rest
    "-s" -> needVal head tail \v rest -> parseBuildArgs (acc { sources = Array.snoc acc.sources v }) rest
    "--sources" -> needVal head tail \v rest -> parseBuildArgs (acc { sources = Array.snoc acc.sources v }) rest
    "-j" -> needVal head tail \v rest -> case Int.fromString v of
      Just n -> parseBuildArgs (acc { jobs = Just n }) rest
      Nothing -> Left ("Invalid integer for " <> head <> ": " <> v)
    "--jobs" -> needVal head tail \v rest -> case Int.fromString v of
      Just n -> parseBuildArgs (acc { jobs = Just n }) rest
      Nothing -> Left ("Invalid integer for " <> head <> ": " <> v)
    "--cwd" -> needVal head tail \v rest -> parseBuildArgs (acc { cwd = Just v }) rest
    other -> Left ("Unknown build option: " <> other)

parseBundleArgs :: BundleArgs -> Array String -> Either String Command
parseBundleArgs acc args = case Array.uncons args of
  Nothing -> Right (Bundle acc)
  Just { head, tail } -> case head of
    "-h" -> Right (ShowHelp bundleHelpText)
    "--help" -> Right (ShowHelp bundleHelpText)
    "--main" -> needVal head tail \v rest -> parseBundleArgs (acc { moduleName = v }) rest
    "--libdir" -> needVal head tail \v rest -> parseBundleArgs (acc { libDir = v }) rest
    "-o" -> needVal head tail \v rest -> parseBundleArgs (acc { outputDir = v }) rest
    "--output" -> needVal head tail \v rest -> parseBundleArgs (acc { outputDir = v }) rest
    other -> Left ("Unknown bundle-app option: " <> other)

parseRunArgs :: RunArgs -> Array String -> Either String Command
parseRunArgs acc args = case Array.uncons args of
  Nothing -> Right (Run acc)
  Just { head, tail } -> case head of
    "-h" -> Right (ShowHelp runHelpText)
    "--help" -> Right (ShowHelp runHelpText)
    "--main" -> needVal head tail \v rest -> parseRunArgs (acc { moduleName = v }) rest
    "--libdir" -> needVal head tail \v rest -> parseRunArgs (acc { libDir = v }) rest
    other -> Left ("Unknown run option: " <> other)

needVal :: forall a. String -> Array String -> (String -> Array String -> Either String a) -> Either String a
needVal flag tail k = case Array.uncons tail of
  Nothing -> Left ("Missing value for option: " <> flag)
  Just { head, tail: rest } -> k head rest

main :: Effect Unit
main = do
  runtimeLibDir <- Host.getRuntimeLibDir
  runCli runtimeLibDir

mainWithRoot :: FilePath -> Effect Unit
mainWithRoot cliRoot = runCli (Path.concat [ cliRoot, "lib" ])

runCli :: FilePath -> Effect Unit
runCli runtimeLibDir = do
  rawArgs <- Host.cliArgs
  case parseCliArgs rawArgs of
    Left err -> do
      Console.error err
      Process.exit' 1
    Right ShowVersion ->
      Console.log purescmVersion
    Right (ShowHelp txt) ->
      Console.log txt
    Right (Build args) ->
      flip runAff_ (runBuild args) case _ of
        Right _ -> pure unit
        Left err -> do
          Console.error (message err)
          Process.exit' 1
    Right (Bundle arg) ->
      launchAff_ $ runBundle runtimeLibDir arg
    Right (Run arg) ->
      launchAff_ $ runRun runtimeLibDir arg

runBuild :: BuildArgs -> Aff Unit
runBuild args = do
  liftEffect $ traverse_ Process.chdir args.cwd

  useMu <-
    if args.fromCoreFn then pure false
    else if args.spago || not (Array.null args.sources) then pure true
    else do
      hasLock <- liftEffect (Host.fileExists "spago.lock")
      hasYaml <- liftEffect (Host.fileExists "spago.yaml")
      pure (hasLock || hasYaml)

  coreFnModules <-
    if useMu then do
      let
        spagoMode = args.spago || Array.null args.sources
        feCfg =
          defaultFrontendConfig
            { workspaceDir = "."
            , spagoMode = spagoMode
            , spagoTest = args.spagoTest
            , spagoPackage = args.spagoPackage
            , sources = args.sources
            , outputDir = args.outputDir
            , emitTcorefn = args.emitTcorefn
            , forceBuild = args.clean
            , quiet = args.quiet
            }
      feRes <- runMuFrontend feCfg
      pure feRes.modules
    else
      loadCoreFnFromDisk args.coreFnDir

  externalDirectives <- map (fromMaybe Map.empty) $ traverse externalDirectivesFromFile
    args.directivesFile

  let
    foreignSemantics = coreForeignSemantics # Map.filterKeys \(Qualified mod _) ->
      mod `notElem`
        -- `Effect.Ref.modify` is implemented as a thread-safe operation
        -- in the `refs` package. Note that `Control.Monad.ST.Internal`
        -- will still be inlined.
        [ Just (ModuleName "Effect.Ref") ]

  -- Collect slimmed optimized modules during PBO (keeping the coordinator hot
  -- path lean and letting PBO GC implementations), then run stateless Chez
  -- Scheme codegen + linear-time Dodo printing across all cores.
  optimizedRef <- liftEffect $ Ref.new (Nil :: List { name :: String, path :: String, backend :: BackendModule })

  let
    onPrepareModule build coreFnMod@(Module { name }) = do
      when (not args.quiet) do
        let total = show build.moduleCount
        let index = show (build.moduleIndex + 1)
        let padding = power " " (SCU.length total - SCU.length index)
        Host.printLine $ Array.fold
          [ "[", padding, index, " of ", total, "] purescm: building ", unwrap name ]
      pure coreFnMod

    onCodegenModule _ (Module { name: ModuleName name, path }) backend _ =
      let
        slimBackend = backend
          { implementations = Map.empty
          , dataTypes = Map.empty
          , dataDecls = []
          , classDecls = []
          , comments = []
          }
      in
        Ref.modify_ (Cons { name, path, backend: slimBackend }) optimizedRef

    buildOpts =
      { analyzeCustom: \_ _ -> Nothing
      , directives: Map.union externalDirectives (parseDirectiveFile chezDefaultDirectives).directives
      , foreignSemantics
      , onPrepareModule
      , onSkipModule: \_ _ -> pure Nothing
      , onCodegenModule
      , traceIdents: Set.empty
      , rewriteLimit: 10_000
      }

  detectedCpus <- liftEffect Host.numCPU
  let
    workerCount =
      if args.sequential then 1
      else case args.jobs of
        Just n | n >= 1 -> n
        _ -> min 8 detectedCpus

  liftEffect do
    if workerCount <= 1 then
      buildModules buildOpts coreFnModules
    else do
      q <- Host.newPboQueue workerCount
      let
        scheduler =
          { fork: Host.forkPboJob q
          , await: Host.awaitPboJob q
          }
      buildModulesParallel { jobs: workerCount, scheduler, onStats: Nothing } buildOpts coreFnModules

  optimizedMods <- liftEffect $ Array.fromFoldable <<< List.reverse <$> Ref.read optimizedRef

  let
    renderOne { name, backend } =
      let
        formatted =
          Dodo.print fastPlainText Dodo.twoSpaces
            $ Printer.printLibrary
            $ codegenModule backend
        libPath = Path.concat [ args.outputDir, name, moduleLib <> schemeExt ]
      in
        { path: libPath, content: formatted }

    libWrites =
      if workerCount <= 1 then map renderOne optimizedMods
      else Host.parMap renderOne optimizedMods

    foreignTargets =
      Array.mapMaybe
        (\{ name, path, backend } ->
          if Map.isEmpty backend.foreign then Nothing
          else
            let
              foreignSiblingPath =
                fromMaybe path (String.stripSuffix (Pattern (Path.extname path)) path) <> schemeExt
              foreignOutputPath = Path.concat [ args.outputDir, name, moduleForeign <> schemeExt ]
            in
              Just { src: foreignSiblingPath, dst: foreignOutputPath, modName: name }
        )
        optimizedMods

  foreignReads <- liftEffect (Host.readTextFilesPar (map _.src foreignTargets))
  let
    foreignWrites =
      Array.mapMaybe
        (\(Tuple target item) ->
          if item.ok then Just { path: target.dst, content: item.value }
          else Nothing
        )
        (Array.zip foreignTargets foreignReads)

  when (not args.quiet) do
    liftEffect $ traverse_
      (\(Tuple _ item) ->
        unless item.ok $ Host.printLine "  Foreign implementation missing."
      )
      (Array.zip foreignTargets foreignReads)

  writeRes <- liftEffect $ Host.writeFilesPar (libWrites <> foreignWrites)
  when (not writeRes.ok) $
    throwError (Aff.error ("Failed to write Scheme outputs: " <> writeRes.error))

runBundle :: FilePath -> BundleArgs -> Aff Unit
runBundle runtimeLibDir args = do
  let outPath = Path.concat [ args.outputDir, "main" ]
  let mainPath = Path.concat [ args.outputDir, "main.ss" ]
  let mainWpoPath = Path.concat [ args.outputDir, "main.wpo" ]
  void $ liftEffect $ Host.mkdirAll args.outputDir
  let
    mainContent = String.joinWith "\n"
      [ "#!chezscheme"
      , "(import (chezscheme)"
      , "        (only (purescm stack-trace) print-stack-trace)"
      , "        (only (purescm finalizers) run-finalizers)"
      , "        (only (" <> args.moduleName <> " lib) main))"
      , "(base-exception-handler (lambda (e) (print-stack-trace e) (exit -1)))"
      , "(collect-request-handler (lambda () (collect) (run-finalizers)))"
      , "(main)"
      ]
  wr <- liftEffect $ Host.writeTextFile mainPath mainContent
  when (not wr.ok) $
    throwError (Aff.error ("Failed to write " <> mainPath <> ": " <> wr.error))
  let
    runtimeLibPath = runtimeLibDir <> "::" <> args.outputDir
    purescmLibPath = args.libDir <> "::" <> args.outputDir
    libDirs = runtimeLibPath <> ":" <> purescmLibPath <> ":"
    arguments = [ "-q", "--libdirs", libDirs ]
    code = Array.fold
      [ "(top-level-program (import (chezscheme))"
      , "  (with-exception-handler (lambda (e) (display-condition e (console-error-port)) (newline (console-error-port)) (exit -1))"
      , "    (lambda ()"
      , "      (compile-profile #f)"
      , "      (optimize-level 3)"
      , "      (compile-file-message #f)"
      , "      (compile-imported-libraries #t)"
      , "      (generate-wpo-files #t)"
      , "      (compile-program \"" <> mainPath <> "\")"
      , "      (compile-whole-program \"" <> mainWpoPath <> "\" \"" <> outPath <> "\"))))"
      ]
  exitCode <- liftEffect $ Host.execScheme arguments code
  if exitCode == 0 then
    Console.log $ "Created " <> outPath
  else
    liftEffect $ Process.exit' exitCode

runRun :: FilePath -> RunArgs -> Aff Unit
runRun runtimeLibDir args = do
  let
    libDirs = runtimeLibDir <> ":" <> args.libDir <> ":"
    arguments = [ "-q", "--libdirs", libDirs ]
    code = Array.fold
      [ "(base-exception-handler (lambda (e)"
      , "  (display-condition e (console-error-port))"
      , "  (newline (console-error-port))"
      , "  (exit -1)))"
      , "(top-level-program (import (chezscheme)"
      , "                           (only (purescm finalizers) run-finalizers)"
      , "                           (only (purescm stack-trace) print-stack-trace)"
      , "                           (only (" <> args.moduleName <> " lib) main))"
      , "  (base-exception-handler (lambda (e) (print-stack-trace e) (exit -1)))"
      , "  (collect-request-handler (lambda () (collect) (run-finalizers)))"
      , "  (main))"
      ]
  exitCode <- liftEffect $ Host.execScheme arguments code
  when (exitCode /= 0) $
    liftEffect $ Process.exit' exitCode

-- | Linear-time, zero-rebox, backtrack-safe plain text printer for Dodo.
-- | Unlike `Dodo.plainText` (O(n^2) string concat in Go) or `List String`
-- | (polymorphic container reboxing), `NativeStrBuf` is an opaque persistent
-- | chunk chain flushed once into a pre-sized `strings.Builder`.
fastPlainText :: forall a. Dodo.Printer Host.NativeStrBuf a String
fastPlainText = Dodo.Printer
  { emptyBuffer: Host.emptyStrBuf
  , writeText: \_ str buff -> Host.appendStrBuf buff str
  , writeIndent: \_ str buff -> Host.appendStrBuf buff str
  , writeBreak: \buff -> Host.appendStrBuf buff "\n"
  , enterAnnotation: \_ _ buff -> buff
  , leaveAnnotation: \_ _ buff -> buff
  , flushBuffer: Host.flushStrBuf
  }
