-- | Running one input line: parse, plan, register, build, link.
module Shenix.Run (
    Outcome (..),
    runLine,
    runPipeline,
) where

import Control.Exception (IOException, try)
import Control.Monad (filterM, forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Aeson (encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Either (fromRight)
import Data.Foldable (toList)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Traversable (mapAccumM)
import Shenix.Builder (StepEnv (..), builderScript)
import Shenix.Config (Config (..), physicalPath)
import Shenix.Derivation (DrvSpec (..), derivationJson, drvNameFor)
import Shenix.Error (ShenixError (..), renderError)
import Shenix.Import (Imported (..), ensureInStore, importPath)
import Shenix.Link (Link (..), applyLink, plannedLinks)
import Shenix.Nix (NixCmd (..), isValidPath, outPathFromShow, runNix, runNixBuild)
import Shenix.Outputs (absolutePathArgs, pathArgs)
import Shenix.Parser (parseLine)
import Shenix.Plan
import Shenix.Progress (Event (..), StepStatus (..), emit)
import Shenix.Resolve (Toolchain (..), resolveToolchain)
import Shenix.StorePath (StorePath (..), storeRootOf)
import Shenix.Syntax
import Shenix.Verbosity (VerboseFlag (..), has)
import System.Directory (doesPathExist, getHomeDirectory, setCurrentDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hFlush, stderr, stdout)
import System.Posix.Files (getFileStatus, isRegularFile)

type App = ExceptT ShenixError IO

-- | Whether the shell should keep reading lines after this one.
data Outcome = Continue ExitCode | Stop ExitCode
    deriving stock (Eq, Show)

runLine :: Config -> Text -> IO Outcome
runLine cfg src = case parseLine src of
    Left err -> failWith err
    Right LineEmpty -> pure (Continue ExitSuccess)
    Right (LineBuiltin b) -> runBuiltin b
    Right (LinePipeline pl) -> runPipeline cfg pl >>= either failWith (const (pure (Continue ExitSuccess)))

failWith :: ShenixError -> IO Outcome
failWith err = TIO.hPutStrLn stderr (renderError err) >> pure (Continue (ExitFailure 1))

runBuiltin :: Builtin -> IO Outcome
runBuiltin = \case
    BuiltinExit 0 -> pure (Stop ExitSuccess)
    BuiltinExit n -> pure (Stop (ExitFailure n))
    BuiltinCd dir -> do
        target <- maybe getHomeDirectory pure dir
        result <- try (setCurrentDirectory target) :: IO (Either IOException ())
        either (const (failWith (CdFailed target))) (const (pure (Continue ExitSuccess))) result

runPipeline :: Config -> Pipeline -> IO (Either ShenixError ())
runPipeline cfg pl = runExceptT $ do
    plan <- liftIO (planInCwd pl)
    imports <- importAll cfg (cwdInputs plan)
    steps <- snd <$> mapAccumM (registerStep cfg imports) Map.empty (planSteps plan)
    reportCache cfg steps
    _ <- ExceptT (runNixBuild cfg (registeredDrv (NE.last steps)))
    deliver cfg plan (registeredOut <$> steps)

planInCwd :: Pipeline -> IO Plan
planInCwd pl = do
    let commands = toList (pipelineSteps pl)
    existing <- filterM doesPathExist (concatMap pathArgs commands)
    hostFiles <- filterM isRegularHostFile (concatMap absolutePathArgs commands)
    pure (planPipeline (HostView (`elem` existing) (`elem` hostFiles)) pl)

{- | Only regular files (following links) are imported; directories could be
huge, and devices or sockets cannot be added to the store.
-}
isRegularHostFile :: FilePath -> IO Bool
isRegularHostFile path = fromRight False <$> tryIO (isRegularFile <$> getFileStatus path)
  where
    tryIO = try :: IO a -> IO (Either IOException a)

importAll :: Config -> [FilePath] -> App (Map FilePath Imported)
importAll cfg paths = Map.fromList <$> traverse importOne (nub paths)
  where
    importOne p = do
        imp <- ExceptT (importPath cfg p)
        emit cfg (EvImported p (importedRoot imp) (importedKind imp))
        pure (p, imp)

-- | A step registered with Nix (not necessarily built yet).
data Registered = Registered
    { registeredStep :: StepPlan
    , registeredDrv :: StorePath
    , registeredOut :: StorePath
    }

type Done = Map Int Registered

registerStep :: Config -> Map FilePath Imported -> Done -> StepPlan -> App (Done, Registered)
registerStep cfg imports done step = do
    tc <- ExceptT (resolveToolchain cfg [commandName (stepCommand step)])
    forM_ (toolchainResolved tc) $ \(c, bin) ->
        when (c == commandName (stepCommand step)) (emit cfg (EvResolved c bin))
    let deps = stepDeps tc imports done step
    ExceptT (ensureInStore cfg (depSrcs deps))
    drv <- addDerivation cfg (drvSpecFor cfg tc step deps)
    out <- ExceptT (runNix cfg (NixDerivationShow drv) "") >>= except . outPathFromShow
    let reg = Registered step drv out
    pure (Map.insert (stepIndex step) reg done, reg)

addDerivation :: Config -> DrvSpec -> App StorePath
addDerivation cfg spec = do
    out <- ExceptT (runNix cfg NixDerivationAdd (LBS.toStrict (encode (derivationJson spec))))
    except (storeRootOf (T.unpack out))

-- | The resolved inputs of one step.
data StepDeps = StepDeps
    { depEnv :: StepEnv
    , depSrcs :: [StorePath]
    , depDrvs :: [StorePath]
    }

stepDeps :: Toolchain -> Map FilePath Imported -> Done -> StepPlan -> StepDeps
stepDeps tc imports done step = StepDeps env srcs drvs
  where
    stdin = stdinSource imports done step
    staged = mapMaybe (resolveStaged imports done) (stepStaged step)
    hostFiles = mapMaybe (\p -> (p,) . fromImport <$> Map.lookup p imports) (stepHostFiles step)
    sources = maybeToList stdin ++ map snd staged ++ map snd hostFiles
    stagedPaths = [(p, sourcePath src) | (p, src) <- staged]
    command = rewriteArgs (Map.fromList [(p, sourcePath src) | (p, src) <- hostFiles]) (stepCommand step)
    env = StepEnv (toolchainBinDirs tc) command (sourcePath <$> stdin) stagedPaths (stepOutputs step)
    srcs = nub (toolchainSrcs tc ++ map importedRoot (concatMap sourceImports sources))
    drvs = nub (map registeredDrv (concatMap sourceSteps sources))

-- | A file a step reads, and what providing it depends on.
data Source = Source
    { sourcePath :: FilePath
    , sourceImports :: [Imported]
    , sourceSteps :: [Registered]
    }

fromImport :: Imported -> Source
fromImport i = Source (importedPath i) [i] []

fromStepOut :: FilePath -> Registered -> Source
fromStepOut sub r = Source (unStorePath (registeredOut r) </> sub) [] [r]

stdinSource :: Map FilePath Imported -> Done -> StepPlan -> Maybe Source
stdinSource imports done step = case stepStdin step of
    StdinNone -> Nothing
    StdinInput f -> fromImport <$> Map.lookup f imports
    StdinPrevious -> fromStepOut "stdout" <$> Map.lookup (stepIndex step - 1) done

resolveStaged :: Map FilePath Imported -> Done -> Staged -> Maybe (FilePath, Source)
resolveStaged imports done (Staged p src) =
    (p,) <$> case src of
        FromCwd -> fromImport <$> Map.lookup p imports
        FromStep k -> fromStepOut ("files" </> p) <$> Map.lookup k done

drvSpecFor :: Config -> Toolchain -> StepPlan -> StepDeps -> DrvSpec
drvSpecFor cfg tc step deps =
    DrvSpec
        { drvName = drvNameFor (commandName (stepCommand step))
        , drvSystem = configSystem cfg
        , drvBuilder = toolchainBash tc
        , drvArgs = ["-c", builderScript (depEnv deps)]
        , drvSrcs = depSrcs deps
        , drvInputDrvs = depDrvs deps
        }

-- | With the @steps@ flag, say which steps are cached before building.
reportCache :: Config -> NonEmpty Registered -> App ()
reportCache cfg steps = when (has ShowSteps (configVerbosity cfg)) $ forM_ steps $ \r -> do
    valid <- liftIO (isValidPath cfg (registeredOut r))
    let step = registeredStep r
        status = if valid then StepCached else StepTodo
    emit cfg (EvStep (stepCommand step) status (registeredOut r))

-- | Link outputs into the working directory; print stdout unless redirected.
deliver :: Config -> Plan -> NonEmpty StorePath -> App ()
deliver cfg plan outs = do
    forM_ (plannedLinks plan (onDisk <$> outs)) (linkIfPresent cfg)
    case planStdout plan of
        Just _ -> pure ()
        Nothing -> liftIO (printStdout (onDisk (NE.last outs)))
  where
    onDisk = StorePath . physicalPath cfg . unStorePath

linkIfPresent :: Config -> Link -> App ()
linkIfPresent cfg link = do
    present <- liftIO (doesPathExist (linkTarget link))
    when present $ do
        ExceptT (applyLink link)
        emit cfg (EvLinked (linkPath link) (linkTarget link))

printStdout :: StorePath -> IO ()
printStdout (StorePath out) = BS.readFile (out </> "stdout") >>= BS.putStr >> hFlush stdout
